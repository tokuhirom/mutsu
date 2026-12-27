use super::immediate_call::continues_expression;
use super::*;
use crate::parser::stmt::simple::lookup_compile_time_constant;

/// `::(EXPR)` glued (no whitespace between `::` and `(`) — the indirect
/// declarator name form (`sub ::(name) (...) {...}`, `method ::(name) {...}`).
/// A `::` NOT glued to `(` (`sub :: (...) {...}`) is the unrelated *null
/// routine name* instead (#8294) and must not reach this function — callers
/// decide the branch on gluedness before calling it.
pub fn parse_indirect_decl_name(input: &str) -> PResult<'_, (String, Expr)> {
    let rest = input
        .strip_prefix("::")
        .ok_or_else(|| PError::expected("indirect declarator name"))?;
    let (rest, _) = parse_char(rest, '(')?;
    let (rest, _) = ws(rest)?;
    let (rest, expr) = expression(rest)?;
    let (rest, _) = ws(rest)?;
    let (rest, _) = parse_char(rest, ')')?;
    let name = if let Expr::Literal(v) = &expr
        && let crate::ast::LitView::Str(s) = v.view()
    {
        s.to_string()
    } else if let Expr::BareWord(s) = &expr {
        // A constant names its value (`class ::(name)`).
        lookup_compile_time_constant(s).unwrap_or_else(|| s.clone())
    } else if let Expr::Var(var) = &expr
        && let Some(value) = lookup_compile_time_constant(var)
    {
        value
    } else if let Expr::Var(var) = &expr
        && let Some(value) = crate::parser::stmt::simple::begin_at_parse::begin_time_value(var)
        && !value.is_nil()
    {
        // A unit variable a parse-time `BEGIN` set (ADR-18342 D5): the name is
        // known now, as on rakudo, so a later bareword naming it is a type.
        value.to_string_value()
    } else {
        INDIRECT_DECL_NAME.to_string()
    };
    Ok((rest, (name, expr)))
}

/// The name of a declarator that takes a `::(EXPR)` name only when `EXPR` is
/// known while compiling (`role ::($name)`, `package ::("P")`), or a plain one.
// Cost: O(l), l = the length of the name as written.
pub fn declared_or_known_name(input: &str) -> PResult<'_, String> {
    if !input.starts_with("::(") {
        return crate::parser::stmt::qualified_ident(input);
    }
    let (rest, (name, _)) = parse_indirect_decl_name(input)?;
    if name == INDIRECT_DECL_NAME {
        refuse_unknown_name(input, rest)?;
        return Err(PError::expected("a name known at compile time"));
    }
    Ok((rest, name))
}

/// Refuses the type name `::(EXPR)` that stands between `input` and `rest`,
/// whose value the parse does not know, when `EXPR` reads a variable: only a
/// constant could be known (`class ::($x)`).
// Cost: O(l + s), l = the length of the name as written, s = open scopes.
pub fn refuse_unknown_name(input: &str, rest: &str) -> Result<(), PError> {
    let written = &input[..input.len() - rest.len()];
    if !written.contains('$') || crate::parser::stmt::simple::sees_computed_constant() {
        return Ok(());
    }
    let expr = written
        .strip_prefix("::(")
        .and_then(|name| name.strip_suffix(')'))
        .unwrap_or(written);
    let message = format!("Name {} is not compile-time known", expr.trim());
    Err(PError::fatal_with_exception(
        message.clone(),
        Box::new(crate::ast::compile_error::CompileError::make_exception(
            "X::AdHoc",
            &[("payload", crate::ast::compile_error::ErrAttr::str(message))],
        )),
    ))
}

/// The name a declarator carries when its `::(EXPR)` name is not a literal.
pub const INDIRECT_DECL_NAME: &str = "__INDIRECT_DECL_NAME__";

/// Parse `sub` declaration.
pub fn sub_decl(input: &str) -> PResult<'_, Stmt> {
    sub_decl_with_semicolon_mode(input, false)
}

pub fn top_level_main_semicolon_decl(input: &str) -> PResult<'_, Stmt> {
    let (rest_after_prefix, has_unit) = if let Some(r) = keyword("unit", input) {
        let (r, _) = ws1(r)?;
        (r, true)
    } else {
        (input, false)
    };
    // Only a `MAIN` can be one: any other routine is parsed once, by the
    // statement parser, not here first. A parse attempt this function backs
    // out of would have run the parse-time effects of the routine's body (a
    // class compose, #20911) a second time.
    if !names_main(rest_after_prefix) {
        return Err(PError::expected("unit-scoped MAIN sub declaration"));
    }
    let input_len = rest_after_prefix.len();
    let (rest, stmt) = sub_decl_with_semicolon_mode(rest_after_prefix, true)?;
    let consumed_len = input_len.saturating_sub(rest.len());
    let consumed = &rest_after_prefix[..consumed_len];
    let has_semicolon_terminator = consumed.trim_end().ends_with(';');
    if has_semicolon_terminator
        && matches!(&stmt, Stmt::SubDecl { name, multi, .. } if *name == crate::sym!("MAIN") && !*multi)
    {
        // `class A { }; unit sub MAIN();` is too late, as for a package (#18588).
        if has_unit
            && (crate::parser::stmt::simple::package_declared()
                || crate::parser::stmt::simple::in_package_body())
        {
            return Err(crate::parser::stmt::class::unit_sub_too_late(
                rest_after_prefix,
                rest,
            ));
        }
        Ok((rest, stmt))
    } else {
        Err(PError::expected("unit-scoped MAIN sub declaration"))
    }
}

/// Whether `input`, a routine declaration after any `unit`, declares a routine
/// named `MAIN`: its declarators (`supersede`, `multi`, `only`, `sub`) and then
/// the name.
// Cost: O(k), k = the length of the declarators and the name.
fn names_main(input: &str) -> bool {
    let mut rest = input;
    while let Some(after) = ["supersede", "multi", "only", "sub"]
        .iter()
        .find_map(|declarator| keyword(declarator, rest))
    {
        rest = ws(after).map_or(after, |(r, _)| r);
    }
    rest.strip_prefix("MAIN").is_some_and(|after| {
        !after.starts_with(|c: char| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'')
    })
}

/// Detect anonymous routines declared with `only`, `multi`, or `proto` and
/// throw a fatal X::Anon::Multi parse error, matching Raku's behavior.
pub fn anon_multi_check(input: &str) -> PResult<'_, Stmt> {
    // Try each declarator keyword
    let declarators = ["only", "multi", "proto"];
    for declarator in &declarators {
        if let Some(after_kw) = keyword(declarator, input) {
            // After the declarator, optionally consume whitespace + routine type
            let after_kw_ws = ws(after_kw).map(|(r, _)| r).unwrap_or(after_kw);
            // rakudo's message IS `An anonymous {routine-type} may not take a
            // {multiness} declarator`, and `roast/S32-exceptions/misc2.t`
            // matches `routine-type => 'method'` on the `multi method` form —
            // so the routine type has to be the real one, not always
            // "routine". (Verified against
            // `raku -e 'class { multi method () { }}'`.)
            let mut routine_type = "routine";
            let after_type = if let Some(r) = keyword("sub", after_kw_ws) {
                ws(r).map(|(r, _)| r).unwrap_or(r)
            } else if let Some(r) = keyword("method", after_kw_ws) {
                routine_type = "method";
                ws(r).map(|(r, _)| r).unwrap_or(r)
            } else {
                after_kw_ws
            };
            // If what follows is `{`, this is an anonymous routine — fatal error.
            if after_type.starts_with('{') {
                return Err(PError::fatal(format!(
                    "X::Anon::Multi: An anonymous {} may not take a {} declarator",
                    routine_type, declarator
                )));
            }
            // If followed by `(`, it could be a function call like `multi()` after
            // `sub multi {}` was defined. Only emit fatal if the `after_type` is
            // the same as `after_kw_ws` (i.e., there was no routine type keyword
            // like `sub`/`method` between the declarator and `(`). When a routine
            // type IS present (e.g. `multi sub (...)`), it's definitely a declaration.
            if after_type.starts_with('(') && after_type != after_kw_ws {
                return Err(PError::fatal(format!(
                    "X::Anon::Multi: An anonymous {} may not take a {} declarator",
                    routine_type, declarator
                )));
            }
            // `(` directly after the declarator keyword could be a function call;
            // don't emit fatal — allow fallback to expression parsing.
        }
    }
    Err(PError::expected("anonymous multi check"))
}

pub fn sub_decl_with_semicolon_mode(
    input: &str,
    allow_main_semicolon_decl: bool,
) -> PResult<'_, Stmt> {
    let (rest, mut stmt) = sub_decl_head(input, allow_main_semicolon_decl)?;
    // More expression after an immediate call (`sub g() { ... }() ~= "b"`,
    // `sub g() { ... }().say`): the declaration is a term of an expression
    // statement, which parses the rest (#20493).
    if matches!(&stmt, Stmt::Ast(node) if matches!(**node, crate::ast::parsed::ParsedStmt::ImmediateCall { .. }))
        && continues_expression(rest)
    {
        return Err(PError::expected("statement end after an immediate call"));
    }
    if keyword("only", input).is_some() {
        super::mark_only(&mut stmt);
    }
    // A plain named sub's text is kept for the rest of the unit: a slang
    // activation can hand it to the slang host (`use Slang &sub`, #17055).
    if let Stmt::SubDecl {
        name, multi: false, ..
    } = &stmt
    {
        let consumed = input.len() - rest.len();
        super::super::simple::record_unit_sub_source(name.as_str(), &input[..consumed]);
    }
    Ok((rest, stmt))
}

fn sub_decl_head(input: &str, allow_main_semicolon_decl: bool) -> PResult<'_, Stmt> {
    let (input, supersede) = if let Some(r) = keyword("supersede", input) {
        let (r, _) = ws1(r)?;
        (r, true)
    } else {
        (input, false)
    };
    let (rest, multi) = if let Some(r) = keyword("multi", input) {
        let (r, _) = ws1(r)?;
        // `multi method of(...)` / `multi method returns(...)` belongs to the
        // method parser; read as a sub named `method` it would take the method
        // name for an `of`/`returns` trait.
        if keyword("sub", r).is_none()
            && (keyword("method", r).is_some() || keyword("submethod", r).is_some())
            && let Some(after) = keyword("method", r).or_else(|| keyword("submethod", r))
            && ws1(after).is_ok()
        {
            return Err(PError::expected("sub declaration"));
        }
        let r = keyword("sub", r).unwrap_or(r);
        let (r, _) = ws(r)?;
        (r, true)
    } else if let Some(r) = keyword("only", input) {
        // `only` is functionally equivalent to a regular sub declaration
        let (r, _) = ws1(r)?;
        let r = keyword("sub", r).unwrap_or(r);
        let (r, _) = ws(r)?;
        (r, false)
    } else {
        let r = keyword("sub", input).ok_or_else(|| PError::expected("sub declaration"))?;
        let (r, _) = ws1(r)?;
        (r, false)
    };
    sub_decl_body(rest, multi, supersede, allow_main_semicolon_decl)
}

/// Record the traits of a routine declaration that change how LATER source
/// parses: associativity and precedence of an operator, `is test-assertion`.
/// Shared by `sub` and `proto sub` declarations.
///
/// Returns the `Routine.prec` hash the traits declare when `name` is an
/// operator with an `is equiv/tighter/looser` or `is assoc` trait (see
/// [`crate::op_prec`]); it is also recorded for the rest of the scope, so a
/// later operator can be declared relative to this one.
pub fn register_parse_affecting_traits(
    name: &str,
    traits: &SubTraits,
) -> Option<crate::op_prec::OpPrec> {
    if let Some(assoc) = traits.associativity.as_ref() {
        super::super::simple::register_user_infix_assoc(name, assoc);
    }
    if traits.is_test_assertion {
        super::super::simple::register_user_test_assertion_sub(name);
    }
    if let Some((trait_name, ref_op)) = &traits.precedence_trait
        && let Some(ref_level) = super::super::simple::resolve_op_precedence(ref_op)
    {
        let level = super::super::simple::declared_level(name, trait_name, ref_op, ref_level);
        super::super::simple::register_op_precedence(name, level);
    } else if super::prec_traits::has_no_level(name, traits) {
        super::super::simple::register_op_precedence(name, super::super::simple::PREC_MISSING);
    }
    declared_op_prec(name, traits)
}

/// The `Routine.prec` hash `traits` declare for the operator `name`.
fn declared_op_prec(name: &str, traits: &SubTraits) -> Option<crate::op_prec::OpPrec> {
    use crate::op_prec::{OpPrec, category_default, for_name, trait_target_name};
    let (category, _) = crate::op_prec::split_op_name(name)?;
    // Without an `is assoc`, `associativity` holds the precedence trait's own
    // name (`traits.rs`), which is not an associativity.
    let assoc = traits
        .associativity
        .as_deref()
        .filter(|a| !matches!(*a, "equiv" | "tighter" | "looser"));
    let mut prec = match &traits.precedence_trait {
        Some((relation, target)) => {
            let target = trait_target_name(target);
            let base = super::super::simple::lookup_op_prec(&target)
                .or_else(|| for_name(&target).map(OpPrec::from_entries))
                .or_else(|| category_default(category).map(OpPrec::from_entries))?;
            OpPrec::relative_to(relation, base)
        }
        // `is assoc` alone changes only the associativity of the operator the
        // name already denotes: a candidate of a built-in operator (Range::
        // SetOps' `multi infix:<(|)> (**@r) is assoc<list>`) keeps the
        // built-in's level, as rakudo's candidates share their proto's `prec`.
        None => super::super::simple::lookup_op_prec(name)
            .or_else(|| for_name(name).map(OpPrec::from_entries))
            .or_else(|| category_default(category).map(OpPrec::from_entries))?,
    };
    match assoc {
        Some(assoc) => prec = prec.with_assoc(assoc),
        None if traits.precedence_trait.is_none() => return None,
        None => {}
    }
    super::super::simple::register_op_prec(name, prec.clone());
    Some(prec)
}

/// The `__prec` custom trait the parser gives the operator sub `name` declared
/// with `associativity` (`is assoc<...>`) and `precedence_trait` (`is
/// tighter(&op)`), or `None` when the declaration has none. The parser and the
/// RakuAST lowering share this builder, so a lowered operator sub carries the
/// marker the parsed one does; it also registers the operator's parse-time
/// associativity and precedence, as parsing the declaration does.
// Cost: O(|name| + |reference|) plus the operator-table lookups.
pub fn op_prec_trait(
    name: &str,
    multi: bool,
    associativity: Option<&String>,
    precedence_trait: Option<&(String, String)>,
) -> Option<(String, Option<Expr>)> {
    let mut traits = SubTraits {
        source_traits: Vec::new(),
        source_spans: Vec::new(),
        is_export: false,
        export_tags: Vec::new(),
        is_test_assertion: false,
        is_rw: false,
        is_raw: false,
        is_hidden_from_backtrace: false,
        return_type: None,
        associativity: associativity.cloned(),
        custom_traits: Vec::new(),
        precedence_trait: precedence_trait.cloned(),
        handles: Vec::new(),
    };
    let declared = register_parse_affecting_traits(name, &traits);
    push_op_prec_trait(name, multi, declared, &mut traits);
    traits.custom_traits.pop()
}

/// Hand a declared `Routine.prec` hash to the runtime as the `__prec` trait.
/// A `multi` candidate with no trait of its own takes the one its operator
/// already has in scope (from its `proto` or an earlier candidate), as the
/// candidates of one Rakudo `proto` share its `prec`.
fn push_op_prec_trait(
    name: &str,
    multi: bool,
    declared: Option<crate::op_prec::OpPrec>,
    traits: &mut SubTraits,
) {
    let prec = match declared {
        Some(prec) => prec,
        None if multi => match super::super::simple::lookup_op_prec(name) {
            Some(prec) => prec,
            None => return,
        },
        None => return,
    };
    traits.custom_traits.push((
        "__prec".to_string(),
        Some(Expr::Literal(crate::ast::Literal::str(prec.encode()))),
    ));
}

pub fn sub_decl_body(
    input: &str,
    multi: bool,
    supersede: bool,
    allow_main_semicolon_decl: bool,
) -> PResult<'_, Stmt> {
    let parsed = sub_decl_body_parsed(input, multi, supersede, allow_main_semicolon_decl);
    if let Ok((
        rest,
        Stmt::SubDecl {
            name,
            body,
            return_type,
            custom_traits,
            ..
        },
    )) = &parsed
    {
        crate::parser::heredoc_timing::check_routine(
            input,
            rest,
            return_type.as_deref(),
            custom_traits,
        )?;
        // Which candidate a call takes is not known here.
        if !multi {
            crate::parser::heredoc_timing::note_routine(input, rest, name.as_str(), body);
        }
    }
    if multi {
        super::install_order::note_multi_installed(parsed)
    } else {
        parsed
    }
}

fn sub_decl_body_parsed(
    input: &str,
    multi: bool,
    supersede: bool,
    allow_main_semicolon_decl: bool,
) -> PResult<'_, Stmt> {
    let input = super::sub_name::after_leading_name_colons(input);
    let name_start = input;
    let (rest, name, name_expr) = if input.starts_with("::") {
        let (rest, (name, expr)) = parse_indirect_decl_name(input)?;
        (rest, name, Some(expr))
    } else {
        // Parse the name without the built-in null-operator check so we can
        // build a richer X::Comp::Group (with pre/post source spans and the
        // `<>`-means-empty-list worry) using the surrounding source text.
        let (rest, name) = parse_sub_name_inner(input, false, true)?;
        if let Some(err) = null_operator_group_error(
            &name,
            &format!("sub {}", &input[..input.len() - rest.len()]),
            rest,
        ) {
            return Err(err);
        }
        // A `:[…]`/`:<…>` colon pair still sitting in `rest` means the name meant
        // to declare an operator and the parser could not read it; say what is
        // wrong with it rather than backtracking to "Missing block".
        if let Some(err) = super::sub_name::operator_name_extension_error(&name, rest, false) {
            return Err(err);
        }
        // Validate circumfix/postcircumfix operator part count
        validate_categorical_parts(&name).map_err(|mut err| {
            err.remaining_len.get_or_insert(rest.len());
            err
        })?;
        // `sub meow:sym<bar> {}` (6.d+): the `:sym<>` colonpair is reserved.
        if let Some(err) = super::sub_name::reserved_sym_colonpair_error(&name) {
            return Err(err);
        }
        // Register user-declared sub so it can be called without parens later
        super::super::simple::register_user_sub(&name);
        super::super::simple::register_user_callable_term_symbol(&name);
        (rest, name, None)
    };
    let name_span = crate::parser::primary::source_span(name_start, rest);
    let name_written = &name_start[..name_start.len() - rest.len()];
    let (rest, _) = ws(rest)?;

    // Parse params
    let has_explicit_signature = rest.starts_with('(');
    let mut signature_start = None;
    let (rest, (params, mut param_defs, return_type)) = if has_explicit_signature {
        let (r, _) = parse_char(rest, '(')?;
        let (r, _) = ws(r)?;
        let sig_from = r;
        let (r, (pd, rt)) = super::parse_routine_params(r)?;
        signature_start = Some((sig_from, r));
        validate_signature_params(&pd, sig_from)?;
        reject_invocant_in_sub(&pd).map_err(|error| error.or_at(r))?;
        reject_attr_params_in_sub(&pd)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        let names: Vec<String> = pd.iter().map(|p| p.name.clone()).collect();
        (r, (names, pd, rt))
    } else {
        (rest, (Vec::new(), Vec::new(), None))
    };

    let (rest, _) = ws(rest)?;
    // Parse traits (is test-assertion, is export, returns ..., etc.)
    let at = rest;
    let (rest, mut traits) = parse_sub_traits(at)?;
    crate::parser::stmt::decl::default_trait::evaluate_deprecation(
        &mut traits.custom_traits,
        &name,
        at,
        rest,
    )?;
    crate::parser::stmt::decl::warn_repeated_routine(&traits.source_traits, name_start);
    super::super::will_complain::refuse_routine(&traits.custom_traits, "a sub", &name, at)?;
    super::refuse_on_non_operator(&traits, "sub", &name, at)?;
    super::prec_traits::refuse_target_without_level(&traits, name_start)?;
    let declared_prec = register_parse_affecting_traits(&name, &traits);
    push_op_prec_trait(&name, multi, declared_prec, &mut traits);
    let (rest, _) = ws(rest)?;
    let mut signature_alternates: Vec<(Vec<String>, Vec<ParamDef>)> = Vec::new();
    let rest = if multi {
        // Multi declarators can chain additional signatures with `| (...)`.
        let mut r = rest;
        loop {
            let (r2, _) = ws(r)?;
            if !r2.starts_with('|') {
                r = r2;
                break;
            }
            let (r3, _) = ws(&r2[1..])?;
            if !r3.starts_with('(') {
                return Err(PError::expected("alternate signature after '|'"));
            }
            let (r4, _) = parse_char(r3, '(')?;
            let (r4, _) = ws(r4)?;
            let alternate = r4;
            let (r4, alt_param_defs) = parse_param_list(r4)?;
            validate_signature_params(&alt_param_defs, alternate)?;
            let (r4, _) = ws(r4)?;
            let (r4, _) = parse_char(r4, ')')?;
            let alt_params: Vec<String> = alt_param_defs.iter().map(|p| p.name.clone()).collect();
            signature_alternates.push((alt_params, alt_param_defs));
            r = r4;
        }
        // Validate: all alternate signatures must have the same set of
        // formal variable names as the primary signature (S13).
        if !signature_alternates.is_empty() {
            let mut primary_names: Vec<&str> = params.iter().map(|s| s.as_str()).collect();
            primary_names.sort();
            for (alt_params, _alt_defs) in &signature_alternates {
                let mut alt_names: Vec<&str> = alt_params.iter().map(|s| s.as_str()).collect();
                alt_names.sort();
                if alt_names != primary_names {
                    return Err(PError::raw(
                        "Multis with multiple signatures must have the same set of formal variable names".to_string(),
                        None,
                    ));
                }
            }
            // Signature alternates (`| (...)`) are an S13-era feature rakudo
            // never implemented; its only spec (S06-signature/
            // multiple-signatures.t) uses `Num` in that era's sense of "any
            // number" (today's `Numeric`) and expects Int/Rat arguments to
            // bind. Translate the constraint at this feature boundary — in
            // every slot, primary included — so the legacy meaning stays
            // confined to the legacy syntax while modern multi dispatch is
            // raku-strict about `Num` (t/multi-num-param-strictness.t).
            for pd in param_defs.iter_mut().chain(
                signature_alternates
                    .iter_mut()
                    .flat_map(|(_, d)| d.iter_mut()),
            ) {
                if pd.type_constraint.as_deref() == Some("Num") {
                    pd.type_constraint = Some("Numeric".to_string());
                }
            }
        }
        r
    } else {
        rest
    };
    // Detect forward declaration: `sub name(...);`.
    if let Some(rest) = rest.strip_prefix(';') {
        // Merge return type for forward declarations too
        let fwd_return_type = return_type.or(traits.return_type.clone());
        // The written traits, as a block-form sub keeps them on its body
        // (`unit sub MAIN() is export;`, #22962).
        let mut written_body = Vec::new();
        crate::ast::routine_trait::attach(&mut written_body, traits.source_traits.clone());
        if allow_main_semicolon_decl && name == "MAIN" && !multi {
            return Ok((
                rest,
                Stmt::SubDecl {
                    is_hidden_from_backtrace: traits.is_hidden_from_backtrace,
                    spans: Default::default(),
                    name: Symbol::intern(&name),
                    name_expr,
                    params,
                    param_defs,
                    return_type: fwd_return_type,
                    associativity: traits.associativity.clone(),
                    precedence_trait: traits.precedence_trait.clone(),
                    signature_alternates,
                    body: written_body.clone(),
                    multi,
                    is_rw: traits.is_rw,
                    is_raw: traits.is_raw,
                    is_export: traits.is_export,
                    export_tags: traits.export_tags.clone(),
                    is_test_assertion: traits.is_test_assertion,
                    supersede,
                    scope: crate::ast::SubScope::My,
                    custom_traits: traits.custom_traits,
                },
            ));
        }
        if !has_explicit_signature {
            return Err(super::unit_scoped_sub(rest));
        }
        // Only `sub MAIN(...);` (the unit-scoped form) may end in a semicolon:
        // rakudo rejects every other bodiless `sub f(...);` as
        // X::UnitScope::Invalid, a forward declaration being spelled
        // `sub f(...) {...}` (#16210).
        if !(name == "MAIN" && allow_main_semicolon_decl) {
            return Err(super::unit_scoped_sub(rest));
        }
        return Ok((
            rest,
            Stmt::SubDecl {
                is_hidden_from_backtrace: traits.is_hidden_from_backtrace,
                spans: Default::default(),
                name: Symbol::intern(&name),
                name_expr,
                params,
                param_defs,
                return_type: fwd_return_type,
                associativity: traits.associativity.clone(),
                precedence_trait: traits.precedence_trait.clone(),
                signature_alternates,
                body: written_body,
                multi,
                is_rw: traits.is_rw,
                is_raw: traits.is_raw,
                is_export: traits.is_export,
                export_tags: traits.export_tags.clone(),
                is_test_assertion: traits.is_test_assertion,
                supersede,
                scope: crate::ast::SubScope::My,
                custom_traits: traits.custom_traits,
            },
        ));
    }
    if rest.is_empty() {
        // A bodyless `sub foo(C of Int)` whose signature parameterizes a
        // non-parametric user type (`C[Int]`) must report X::NotParametric, not
        // "missing block" — raku evaluates the `of` parameterization while
        // parsing the signature, before noticing the absent body. We can't tell
        // parametric from non-parametric here, so emit a bodyless stub and let
        // the compile-time pre-pass (validate_param_type_constraints) raise
        // X::NotParametric for declared classes/packages. Only do this when the
        // base names a user-declared type, so builtin parametric forms like
        // `sub foo(Array[Int])` still report the missing block.
        let parameterizes_user_type = param_defs.iter().any(|pd| {
            pd.type_constraint
                .as_deref()
                .and_then(|tc| tc.split_once('['))
                .map(|(base, _)| base.trim())
                .is_some_and(|base| {
                    !base.is_empty()
                        && base.starts_with(|c: char| c.is_ascii_uppercase())
                        && super::super::simple::is_user_declared_type(base)
                })
        });
        if parameterizes_user_type {
            let merged_return_type = return_type.or(traits.return_type);
            return Ok((
                rest,
                Stmt::SubDecl {
                    is_hidden_from_backtrace: traits.is_hidden_from_backtrace,
                    spans: Default::default(),
                    name: Symbol::intern(&name),
                    name_expr,
                    params,
                    param_defs,
                    return_type: merged_return_type,
                    associativity: traits.associativity,
                    precedence_trait: traits.precedence_trait,
                    signature_alternates,
                    body: Vec::new(),
                    multi,
                    is_rw: traits.is_rw,
                    is_raw: traits.is_raw,
                    is_export: traits.is_export,
                    export_tags: traits.export_tags,
                    is_test_assertion: traits.is_test_assertion,
                    supersede,
                    scope: crate::ast::SubScope::My,
                    custom_traits: traits.custom_traits,
                },
            ));
        }
    }
    if !has_explicit_signature && !rest.starts_with('{') && super::is_declarator_of(&name, rest) {
        return Err(PError::expected("sub body '{ ... }'"));
    }
    super::require_routine_block(rest)?;
    let slurpy_scope = super::outer_slurpy::enter_routine_body(&param_defs, false);
    let brace = rest;
    let routine_body = super::super::simple::announce_routine_body(
        crate::rakuast::slang_block_scope::RoutineKind::Sub,
        &name,
        has_explicit_signature.then_some(param_defs.as_slice()),
    );
    let (rest, mut body) = if super::any_sigilless(&param_defs)
        || super::any_callable_param(&param_defs)
        || super::has_type_capture(&param_defs)
    {
        let (r, _) = parse_char(rest, '{')?;
        super::super::simple::push_scope();
        super::super::simple::mark_current_scope_routine_body();
        super::register_sigilless_terms(&param_defs);
        super::register_callable_param_terms(&param_defs);
        super::register_body_type_captures(&param_defs);
        let mut result = block_inner(r);
        super::super::simple::finish_block_anon_states(&mut result);
        super::super::simple::pop_scope();
        let (rest, mut body) = result?;
        super::hoist_nested_also(&r[..r.len() - rest.len()], &mut body);
        (rest, body)
    } else {
        match routine_block(rest) {
            Ok(ok) => ok,
            Err(_) if name.starts_with("trait_auxiliary:<") => consume_raw_sub_body(rest)?,
            Err(err) => return Err(err),
        }
    };
    drop(routine_body);
    drop(slurpy_scope);
    // A routine declared with an explicit signature (`sub f() { ... }`, even an
    // empty one) cannot also use placeholder variables in its body — that would
    // override the existing signature. This is X::Signature::Placeholder.
    if has_explicit_signature
        && let Some(err) = placeholder_overrides_signature_error(&body, &param_defs)
    {
        return Err(err);
    }
    // When no explicit signature is given, collect placeholder variables
    // ($^a, $^b, &^c, etc.) from the body as implicit parameters.
    let (params, param_defs) =
        crate::ast::implicit_placeholder_signature(params, param_defs, &body);
    traits.take_also(&mut body);
    // Merge return type: `-->` from inside params has priority, then `returns`/`of` traits.
    // Declaring the return type twice (e.g. `sub f(--> List) returns Str { }`) is
    // X::Redeclaration of the return type.
    if let (Some(inner), Some(trait_rt)) = (&return_type, &traits.return_type) {
        let msg = format!(
            "X::Redeclaration: Redeclaration of return type for '{}' (previous return type was {}).",
            name, inner
        );
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert("symbol", crate::ast::compile_error::ErrAttr::str(name));
        attrs.insert(
            "what",
            crate::ast::compile_error::ErrAttr::str("return type".to_string()),
        );
        let _ = trait_rt;
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Redeclaration"),
            attrs,
        );
        return Err(PError::fatal_with_exception(msg, Box::new(ex)));
    }
    let merged_return_type = return_type.or(traits.return_type);
    let mut param_defs = param_defs;
    crate::ast::does_target::mark_does_targets(&name, &mut param_defs, &body);
    crate::ast::slurpy_elems::mark_exposed_slurpies(&mut param_defs, &body);
    crate::ast::routine_trait::attach(&mut body, traits.source_traits);
    let sub_name_sym = Symbol::intern(&name);
    let spans = super::routine_spans(
        name_span,
        signature_start,
        &param_defs,
        traits.source_spans,
        brace,
        rest,
        &body,
    );
    let mut sub_decl = Stmt::SubDecl {
        is_hidden_from_backtrace: traits.is_hidden_from_backtrace,
        spans,
        name: sub_name_sym,
        name_expr,
        params,
        param_defs,
        return_type: merged_return_type,
        associativity: traits.associativity,
        precedence_trait: traits.precedence_trait,
        signature_alternates,
        body,
        multi,
        is_rw: traits.is_rw,
        is_raw: traits.is_raw,
        is_export: traits.is_export,
        export_tags: traits.export_tags,
        is_test_assertion: traits.is_test_assertion,
        supersede,
        scope: crate::ast::SubScope::My,
        custom_traits: traits.custom_traits,
    };
    super::note_written_name(&mut sub_decl, name_written);
    // Check for immediate invocation: `sub foo(...) { ... }(args)`.
    // Only if `(` follows without a newline (same-line invocation).
    let has_newline = rest[..rest.len().min(rest.find('(').unwrap_or(rest.len()))].contains('\n');
    if !has_newline
        && rest.starts_with('(')
        && let Ok((r, call_args)) = super::super::parse_stmt_call_args(rest)
    {
        let positional_args: Vec<Expr> = call_args
            .into_iter()
            .filter_map(|arg| match arg {
                crate::ast::CallArg::Positional(e) => Some(e),
                crate::ast::CallArg::Slip(e) => Some(Expr::Unary {
                    op: crate::token_kind::TokenKind::Pipe,
                    expr: Box::new(e),
                    word: false,
                }),
                _ => None,
            })
            .collect();
        return Ok((
            r,
            crate::parser::stmt::control::parsed_block::finish_total(
                crate::ast::parsed::ParsedStmt::ImmediateCall {
                    decl: Box::new(sub_decl),
                    args: positional_args,
                },
            ),
        ));
    }
    Ok((rest, sub_decl))
}

pub fn consume_raw_sub_body(input: &str) -> PResult<'_, Vec<Stmt>> {
    if !input.starts_with('{') {
        return Err(PError::expected("sub body"));
    }
    let mut depth = 0u32;
    let mut i = 0usize;
    while i < input.len() {
        let ch = input[i..]
            .chars()
            .next()
            .ok_or_else(|| PError::expected("closing '}'"))?;
        let len = ch.len_utf8();
        match ch {
            '{' => depth += 1,
            '}' => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    return Ok((&input[i + len..], Vec::new()));
                }
            }
            '\\' => {
                i += len;
                if i < input.len() {
                    let next_len = input[i..].chars().next().map(|c| c.len_utf8()).unwrap_or(0);
                    i += next_len;
                    continue;
                }
            }
            '\'' | '"' => {
                let quote = ch;
                i += len;
                while i < input.len() {
                    let c = input[i..]
                        .chars()
                        .next()
                        .ok_or_else(|| PError::expected("string close"))?;
                    let c_len = c.len_utf8();
                    if c == '\\' {
                        i += c_len;
                        if i < input.len() {
                            let n_len =
                                input[i..].chars().next().map(|n| n.len_utf8()).unwrap_or(0);
                            i += n_len;
                            continue;
                        }
                    }
                    i += c_len;
                    if c == quote {
                        break;
                    }
                }
                continue;
            }
            _ => {}
        }
        i += len;
    }
    Err(PError::expected("closing '}'"))
}
