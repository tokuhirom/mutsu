use super::super::super::expr::expression;
use super::super::super::helpers::{skip_balanced_parens, ws, ws1};
use super::super::super::parse_result::{PError, opt_char};
use super::super::sub::takes_postfix;
use super::super::{ident, keyword, qualified_ident};
use super::constant_subset::{constant_decl, subset_decl_scoped, subset_declaration};
use super::{
    class_decl_body, method_decl_body, method_decl_body_my, module_decl, package_decl_my,
    parse_statement_modifier, role_decl, sub_decl_body,
};
use crate::ast::Stmt;
use crate::parser::parse_result::PResult;
use crate::symbol::Symbol;

/// A `my <Type> sub f(--> OtherType)` declares the return type twice, which is
/// X::Redeclaration of the return type.
fn return_type_redeclaration(name: &Symbol, previous: &str) -> PError {
    let msg = format!(
        "X::Redeclaration: Redeclaration of return type for '{}' (previous return type was {}).",
        name.resolve(),
        previous
    );
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "symbol",
        crate::ast::compile_error::ErrAttr::str(name.resolve()),
    );
    attrs.insert(
        "what",
        crate::ast::compile_error::ErrAttr::str("return type".to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Redeclaration"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

use super::super::sub::parse_type_constraint_expr;

/// The scope of a routine declared after `my` / `our` / `state`: a written
/// `my` is kept apart from a bare `sub f` for `$*SCOPE` (#20471).
fn written_scope(is_our: bool, is_state: bool) -> crate::ast::SubScope {
    if is_our {
        crate::ast::SubScope::Our
    } else if is_state {
        crate::ast::SubScope::My
    } else {
        crate::ast::SubScope::WrittenMy
    }
}

/// The routine declaration at `input`, scoped as after `our`.
pub(in crate::parser::stmt) fn our_routine(input: &str) -> PResult<'_, Stmt> {
    try_keyword_dispatch(input, false, true, true)?
        .ok_or_else(|| PError::expected("routine declaration"))
}

/// Try to dispatch to keyword-based declarations (typed routines, multi, sub, method, etc.)
/// Returns `None` if no keyword matched (fall through to variable parsing).
pub(super) fn try_keyword_dispatch(
    rest: &str,
    is_state: bool,
    is_our: bool,
    apply_modifier: bool,
) -> Result<Option<(&str, Stmt)>, PError> {
    let parsed = keyword_declaration(rest, is_state, is_our, apply_modifier)?;
    // An `our` routine is reachable as `Package::name` from here on.
    if is_our && let Some((_, stmt)) = &parsed {
        crate::parser::stmt::simple::note_our_routine(stmt);
    }
    Ok(parsed)
}

/// The declaration [`try_keyword_dispatch`] reads.
fn keyword_declaration(
    rest: &str,
    is_state: bool,
    is_our: bool,
    apply_modifier: bool,
) -> Result<Option<(&str, Stmt)>, PError> {
    // Typed routine declarations, e.g. `my Bool sub f(...) { ... }`.
    if let Some((after_type, routine_type)) = parse_type_constraint_expr(rest)
        && routine_type
            .chars()
            .next()
            .is_some_and(|c| c.is_ascii_uppercase())
    {
        let (after_type, _) = ws(after_type)?;
        if let Some(r) = keyword("multi", after_type) {
            let (r, _) = ws1(r)?;
            let r = keyword("sub", r)
                .map(|r2| ws(r2).map(|(r3, _)| r3).unwrap_or(r2))
                .unwrap_or(r);
            let (r, mut stmt) = sub_decl_body(r, true, false, false)?;
            if let Stmt::SubDecl {
                name,
                return_type,
                scope,
                ..
            } = &mut stmt
            {
                match return_type {
                    Some(existing) => return Err(return_type_redeclaration(name, existing)),
                    None => *return_type = Some(routine_type),
                }
                *scope = written_scope(is_our, is_state);
            }
            return Ok(Some((r, stmt)));
        }
        if let Some(r) = keyword("sub", after_type) {
            let (r, _) = ws1(r)?;
            let (r, mut stmt) = sub_decl_body(r, false, false, false)?;
            if let Stmt::SubDecl {
                name,
                return_type,
                scope,
                ..
            } = &mut stmt
            {
                match return_type {
                    Some(existing) => return Err(return_type_redeclaration(name, existing)),
                    None => *return_type = Some(routine_type),
                }
                *scope = written_scope(is_our, is_state);
            }
            return Ok(Some((r, stmt)));
        }
        // `my Str subset MyStr [where ...]` — shorthand subset with prefix base type
        if let Some(r) = keyword("subset", after_type) {
            let (r, _) = ws1(r)?;
            let (r, name) = qualified_ident(r)?;
            // Register so a later `$x ~~ MyStr` parses the name as a type term, not
            // the `S///` substitution operator (see constant_subset.rs / subtypes.t 68).
            super::super::simple::register_user_type(&name);
            let (mut r, _) = ws(r)?;
            while let Some(r2) = keyword("is", r) {
                let (r2, _) = ws1(r2)?;
                let (r2, trait_name) = ident(r2)?;
                let (r2, _) = ws(r2)?;
                if trait_name == "export" {
                    r = skip_balanced_parens(r2);
                    let (r2, _) = ws(r)?;
                    r = r2;
                } else {
                    r = r2;
                }
            }
            let (r, predicate) = if let Some(r2) = keyword("where", r) {
                let (r2, _) = ws(r2)?;
                let (r2, pred) = expression(r2)?;
                crate::parser::stmt::sub_param::where_constraint::refuse_double_closure(&pred)?;
                (r2, Some(pred))
            } else {
                (r, None)
            };
            let (r, _) = ws(r)?;
            let (r, _) = opt_char(r, ';');
            return Ok(Some((
                r,
                Stmt::SubsetDecl {
                    spans: Default::default(),
                    name: Symbol::intern(&name),
                    base: routine_type,
                    // `my Str subset MyStr` writes the base type as a prefix,
                    // so it is explicit just as `subset MyStr of Str` is.
                    base_is_explicit: true,
                    predicate,
                    version: super::super::simple::current_language_version(),
                    is_export: false,
                    export_tags: Vec::new(),
                    custom_traits: Vec::new(),
                    is_my: !is_our,
                    decl_id: crate::ast::next_class_decl_id(),
                },
            )));
        }
        // Check for multiple prefix constraints on routine
        if let Some((after_second_type, _second_tc)) = parse_type_constraint_expr(after_type) {
            let (declarator, _) = ws(after_second_type)?;
            if keyword("sub", declarator).is_some() || keyword("multi", declarator).is_some() {
                return Err(PError::raw(
                    super::MULTIPLE_CONSTRAINTS.to_string(),
                    Some(after_second_type.len()),
                ));
            }
        }
    }

    // my multi [sub] name(...) { ... }
    if let Some(r) = keyword("multi", rest) {
        let (r, _) = ws1(r)?;
        // `my multi regex name { ... }` joins no dispatcher and binds no name
        // (#24596): what is left is the regex, a value like an anonymous one's.
        if ["regex", "token", "rule"].iter().any(|word| {
            keyword(word, r)
                .and_then(|after| ws1(after).ok())
                .is_some_and(|(name, _)| ident(name).is_ok())
        }) {
            let (r, stmt) = super::super::class::token_decl(r)?;
            let (Stmt::TokenDecl { mut body, .. } | Stmt::RuleDecl { mut body, .. }) = stmt else {
                return Err(PError::expected("regex declaration"));
            };
            let stmt = body
                .pop()
                .ok_or_else(|| PError::expected("regex declaration"))?;
            if apply_modifier {
                return parse_statement_modifier(r, stmt).map(Some);
            }
            return Ok(Some((r, stmt)));
        }
        // `my multi method` is a lexical multi-method declaration.  Keep the
        // `method` keyword in the method-declaration path so the resulting AST
        // retains the invocant and method declarator markers.  Treating it as
        // the optional `sub` keyword below makes `method` the routine name and
        // eventually reports the misleading "my used" error from the body.
        if let Some(r) = keyword("method", r) {
            let (r, _) = ws1(r)?;
            return if is_our {
                method_decl_body(r, true, true).map(Some)
            } else {
                method_decl_body_my(r, true, false).map(Some)
            };
        }
        if let Some(r) = keyword("submethod", r) {
            let (r, _) = ws1(r)?;
            return scoped_submethod(r, true, is_our).map(Some);
        }
        let r = keyword("sub", r)
            .map(|r2| ws(r2).map(|(r3, _)| r3).unwrap_or(r2))
            .unwrap_or(r);
        let (r, mut stmt) = sub_decl_body(r, true, false, false)?;
        if let Stmt::SubDecl { scope, .. } = &mut stmt {
            *scope = written_scope(is_our, is_state);
        }
        return Ok(Some((r, stmt)));
    }

    // my/our only [sub] name(...) { ... }: `only` is the explicit non-multi
    // declarator, a plain routine declaration.
    if let Some(r) = keyword("only", rest)
        && let Ok((r, _)) = ws1(r)
        && !r.starts_with('{')
        && !r.starts_with('(')
    {
        let r = keyword("sub", r)
            .map(|r2| ws(r2).map(|(r3, _)| r3).unwrap_or(r2))
            .unwrap_or(r);
        let (r, mut stmt) = sub_decl_body(r, false, false, false)?;
        crate::parser::stmt::sub::mark_only(&mut stmt);
        if let Stmt::SubDecl { scope, .. } = &mut stmt {
            *scope = written_scope(is_our, is_state);
        }
        return Ok(Some((r, stmt)));
    }

    // my sub name(...) { ... }   or anonymous   my sub { ... } / my sub (...) { ... }
    if let Some(after_sub) = keyword("sub", rest) {
        let (after_ws, _) = ws(after_sub)?;
        // No name (next token is the signature or block) -> anonymous sub. `my`
        // scopes nothing nameable here, so parse `sub {...}` and any trailing
        // postfix (e.g. `my sub {42}()`) as an ordinary expression.
        if after_ws.starts_with('{') || after_ws.starts_with('(') {
            let (r, expr) = expression(rest)?;
            return Ok(Some((r, Stmt::Expr(expr))));
        }
        let (r, _) = ws1(after_sub)?;
        let (r, mut stmt) = sub_decl_body(r, false, false, false)?;
        if let Stmt::SubDecl { scope, .. } = &mut stmt {
            *scope = written_scope(is_our, is_state);
        }
        return Ok(Some((r, stmt)));
    }

    // my/our method name(...) { ... }
    if let Some(r) = keyword("method", rest) {
        let (r, _) = ws1(r)?;
        let (r, stmt) = if is_our {
            method_decl_body(r, false, true)?
        } else {
            method_decl_body_my(r, false, false)?
        };
        // `my method m { … }.name`: the declaration is a term.
        if apply_modifier && takes_postfix(r) {
            return Err(PError::expected("statement end after a method declaration"));
        }
        return Ok(Some((r, stmt)));
    }

    // my/our submethod name(...) { ... }
    if let Some(r) = keyword("submethod", rest) {
        let (r, _) = ws1(r)?;
        return scoped_submethod(r, false, is_our).map(Some);
    }

    // my class Name is Parent { ... }
    if let Some(r) = keyword("class", rest) {
        let (r, _) = ws1(r)?;
        let (r, mut stmt) = class_decl_body(r, !is_our)?;
        super::super::class::apply_supersede(&mut stmt, "class");
        // `my class T { ... }.new(...)` is a postfix on the type object, as
        // for the unscoped `class` (see `reject_trailing_postfix`).
        super::super::class::reject_trailing_postfix(r)?;
        return Ok(Some((r, stmt)));
    }
    // our native Name is Type is ctype<...> is repr<...> { ... }
    if let Some(r) = keyword("native", rest) {
        let (r, _) = ws1(r)?;
        let (r, mut stmt) = class_decl_body(r, !is_our)?;
        if let Stmt::ClassDecl { is_native, .. } = &mut stmt {
            *is_native = true;
        }
        return Ok(Some((r, stmt)));
    }
    // my grammar Name { ... }
    if keyword("grammar", rest).is_some() {
        return super::super::class::grammar_decl_my(rest, !is_our).map(Some);
    }
    // my role Name[...] { ... }
    if keyword("role", rest).is_some() {
        let (r, mut stmt) = role_decl(rest)?;
        // A `my role` is lexically scoped (private to its declaring scope). Mark it
        // so the role-body forbidden-declaration check allows it inside another role,
        // mirroring how `my class` is permitted inside a role.
        if !is_our && let Stmt::RoleDecl { is_lexical, .. } = &mut stmt {
            *is_lexical = true;
        }
        return Ok(Some((r, stmt)));
    }
    // my module Name { ... }
    if keyword("module", rest).is_some() {
        let (r, mut stmt) = module_decl(rest)?;
        // `our module` is the default scope; `my module` is lexical.
        if !is_our {
            mark_package_lexical(&mut stmt);
        }
        return Ok(Some((r, stmt)));
    }
    // my/our package Name { ... }
    // `our package` keeps `is_my = false` so the package stays visible
    // outside its declaring block scope.
    if keyword("package", rest).is_some() {
        let (r, mut stmt) = package_decl_my(rest)?;
        if is_our && let Stmt::Package { is_my, .. } = &mut stmt {
            *is_my = false;
        }
        return Ok(Some((r, stmt)));
    }
    // my subset Name of BaseType where ...
    if let Some(after) = keyword("subset", rest) {
        // `my subset :: of T where ...`: the unnamed one is the term's type.
        if after.trim_start().starts_with("::")
            && let Ok((r, term)) = super::constant_subset::inline_subset_term(after)
        {
            return Ok(Some((r, Stmt::Expr(term))));
        }
        // `(my subset S of Int; 3)`: the statement goes on behind the term.
        let declare = if apply_modifier {
            subset_decl_scoped
        } else {
            subset_declaration
        };
        return declare(rest, !is_our).map(Some);
    }
    // my constant $x = ...
    if keyword("constant", rest).is_some() {
        let (r, mut stmt) = constant_decl(rest)?;
        if let Stmt::VarDecl {
            is_our: ref mut our_flag,
            ..
        } = stmt
        {
            *our_flag = is_our;
        }
        if apply_modifier {
            let (r, stmt) =
                crate::parser::stmt::word_logical_split::wrap_declaration_tail(r, stmt)?;
            return parse_statement_modifier(r, stmt).map(Some);
        }
        return Ok(Some((r, stmt)));
    }
    // my regex/token/rule Name { ... }
    if let Some(after) = keyword("regex", rest)
        .or_else(|| keyword("token", rest))
        .or_else(|| keyword("rule", rest))
    {
        // `my regex ($x) { ... }` / `my token { ... }`: an anonymous one is
        // the same term the unscoped declarator makes.
        let (body, _) = ws(after)?;
        if body.starts_with(['{', '(']) {
            let (r, expr) = expression(rest)?;
            let stmt = Stmt::Expr(expr);
            if apply_modifier {
                return parse_statement_modifier(r, stmt).map(Some);
            }
            return Ok(Some((r, stmt)));
        }
        let (rest, mut stmt) = super::super::class::token_decl_scoped(rest, true)?;
        // Record the `my`/`our` scope so a duplicate `my token`/`our token` in one
        // grammar body is detected as X::Redeclaration. `my` is the default
        // declarator here (not `state`, not `our`).
        if let Stmt::TokenDecl {
            is_my: tok_is_my,
            is_our: tok_is_our,
            ..
        }
        | Stmt::RuleDecl {
            is_my: tok_is_my,
            is_our: tok_is_our,
            ..
        } = &mut stmt
        {
            *tok_is_our = is_our;
            *tok_is_my = !is_state && !is_our;
        }
        if apply_modifier {
            return parse_statement_modifier(rest, stmt).map(Some);
        }
        return Ok(Some((rest, stmt)));
    }

    // my/our <declarator> Name { ... } for a declarator registered through a
    // `use`d module's EXPORTHOW::DECLARE block (e.g. OO::Monitors' `monitor`).
    // Checked after every built-in keyword above, so a module cannot shadow
    // `class`/`role`/`subset`/.... Mirrors the unscoped `class::declare_decl`.
    for kw in super::super::simple::declare_keyword_names() {
        let Some(r) = keyword(&kw, rest) else {
            continue;
        };
        let (r, _) = ws1(r)?;
        let (r, mut stmt) = class_decl_body(r, !is_our)?;
        // Through the export wrapper: `our event X is export { ... }` parses
        // to the declaration inside an export registration, and a mark set
        // only on a bare `ClassDecl` left the exported class without its
        // declarator's HOW.
        if let Some(Stmt::ClassDecl { marks, .. }) =
            crate::ast::package_header::declaration_mut(&mut stmt)
        {
            marks.declarator = Some(kw);
        }
        return Ok(Some((r, stmt)));
    }

    Ok(None)
}

/// Mark the package a `my module` declaration parsed to as lexical, whether it
/// is bare or wrapped with its adverbs and export registration.
// Cost: O(p), p = statements in the wrapper.
fn mark_package_lexical(stmt: &mut Stmt) {
    if let Some(Stmt::Package { is_my, .. }) = crate::ast::package_header::declaration_mut(stmt) {
        *is_my = true;
    }
}

/// The declaration of a `my` or `our` submethod, from its name on.
// Cost: O(n), n = length of the declaration.
fn scoped_submethod(input: &str, multi: bool, is_our: bool) -> PResult<'_, Stmt> {
    // `method_decl_body*` parses the shared declarator grammar and leaves
    // `is_submethod` false, so the keyword has to be recorded here or the
    // declaration is indistinguishable from a `method` one from this point on.
    let (rest, mut stmt) = if is_our {
        method_decl_body(input, multi, true)?
    } else {
        method_decl_body_my(input, multi, false)?
    };
    if let Stmt::MethodDecl { is_submethod, .. } = &mut stmt {
        *is_submethod = true;
    }
    Ok((rest, stmt))
}
