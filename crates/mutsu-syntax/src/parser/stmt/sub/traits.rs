use super::export_trait::parse_export_trait_tags;
use super::trait_type::parse_trait_type_name;
use super::*;

/// A `returns`/`of` trait whose type-name expression fails to parse at all
/// (`sub foo() returns !!!wtf??? { }`) is rakudo's `X::Syntax::Malformed:
/// Malformed trait` — not the generic "Confused" the unconverted parse error
/// would otherwise surface as. Mirrors `malformed_initializer`'s contract
/// (`stmt/decl/my_decl_assign.rs`): only convert an error that failed
/// immediately (no partial parse to prefer) and isn't already a fatal or
/// structured-exception error.
fn malformed_trait(err: PError, type_input: &str) -> PError {
    let failed_immediately = err.remaining_len.is_none_or(|len| len >= type_input.len());
    if err.exception.is_some() || err.is_fatal() || !failed_immediately {
        return err;
    }
    PError::malformed("trait", type_input)
}

/// The name after `is`: a Raku identifier, optionally package-qualified
/// (`Foo::Bar`). Each `::` must be followed by another identifier segment, so
/// a trailing `::` is left unconsumed.
fn parse_qualified_trait_name(input: &str) -> PResult<'_, &str> {
    let (mut rest, _) = parse_raku_ident(input)?;
    while let Some(after) = rest.strip_prefix("::") {
        match parse_raku_ident(after) {
            Ok((r, _)) => rest = r,
            Err(_) => break,
        }
    }
    Ok((rest, &input[..input.len() - rest.len()]))
}

/// Result of parsing sub traits.
#[derive(Default)]
pub struct SubTraits {
    pub source_traits: Vec<crate::ast::routine_trait::RoutineTrait>,
    /// Where each of `source_traits` was written (ADR-10723 Stage 2).
    pub source_spans: Vec<crate::ast::parsed::TraitSpans>,
    pub is_export: bool,
    pub export_tags: Vec<String>,
    pub is_test_assertion: bool,
    pub is_rw: bool,
    pub is_raw: bool,
    /// `is hidden-from-backtrace`.
    pub is_hidden_from_backtrace: bool,
    pub return_type: Option<String>,
    pub associativity: Option<String>,
    /// Non-builtin trait names (e.g. `me'd`) for custom `trait_mod:<is>` dispatch,
    /// with optional argument expression.
    pub custom_traits: Vec<(String, Option<crate::ast::Expr>)>,
    /// Precedence trait: (trait_name, reference_operator).
    /// trait_name is one of "tighter", "looser", "equiv".
    /// reference_operator is the operator symbol or full name (e.g. `*`, `+`, `infix:<+>`, `prefix:<foo>`).
    pub precedence_trait: Option<(String, String)>,
    /// `handles` specifications on a method declaration, e.g.
    /// `method Str() handles 'uc' { ... }`.
    pub handles: Vec<crate::ast::HandleSpec>,
}

/// Parse sub/method traits like `is test-assertion`, `is export`, `returns Str`, `of Num`, etc.
/// Returns `SubTraits` indicating which traits were found.
pub fn parse_sub_traits(input: &str) -> PResult<'_, SubTraits> {
    parse_sub_traits_upto(input, None)
}

/// [`parse_sub_traits`] stopping after `limit` traits (a slang token's
/// `<trait>` is one trait, ADR-15762 §2.3).
// Cost: O(n), n = size of the traits read.
pub fn parse_sub_traits_upto(mut input: &str, limit: Option<usize>) -> PResult<'_, SubTraits> {
    use crate::ast::routine_trait::{RoutineTrait, TraitArgument};
    let mut source_traits = Vec::new();
    let mut is_export = false;
    let mut export_tags: Vec<String> = Vec::new();
    let mut is_test_assertion = false;
    let mut is_rw = false;
    let mut is_raw = false;
    let mut is_hidden_from_backtrace = false;
    let mut return_type = None;
    let mut associativity = None;
    let mut custom_traits: Vec<(String, Option<crate::ast::Expr>)> = Vec::new();
    let mut precedence_trait: Option<(String, String)> = None;
    let mut handles: Vec<crate::ast::HandleSpec> = Vec::new();
    let mut source_spans = Vec::new();
    let mut trait_start: Option<&str> = None;
    loop {
        // The traits the previous round recorded were written from its start
        // up to here.
        if let Some(start) = trait_start {
            while source_spans.len() < source_traits.len() {
                source_spans.push(trait_spans(start, input));
            }
        }
        let (r, _) = ws(input)?;
        trait_start = Some(r);
        if r.starts_with('{') || r.is_empty() || limit.is_some_and(|n| source_traits.len() >= n) {
            return Ok((
                r,
                SubTraits {
                    source_traits,
                    source_spans,
                    is_export,
                    export_tags,
                    is_test_assertion,
                    is_rw,
                    is_raw,
                    is_hidden_from_backtrace,
                    return_type,
                    associativity,
                    custom_traits: custom_traits.clone(),
                    precedence_trait,
                    handles: handles.clone(),
                },
            ));
        }
        // A slang's own trait (`trait_mod:sym<for>`) is tried first (#13370).
        if let Some(e) = crate::parser::stmt::simple::trait_mod_hook(r) {
            return Err(e);
        }
        if let Some(r_after) = keyword("handles", r) {
            // No space before the angle-word list is legal — `method build
            // handles<token node at-rule> { ... }` is how CSS::Grammar::Actions
            // (and Raku's own documentation) spells it — so only OPTIONAL
            // whitespace may be required here. `keyword` already guards the word
            // boundary, so `handlesfoo` still never matches. The attribute form
            // in `has_decl.rs` has always used `ws` for the same reason.
            let (r_after, _) = ws(r_after)?;
            let mut rest_out = r_after;
            let before = handles.len();
            super::super::decl::parse_handle_specs(r_after, &mut handles, &mut rest_out)?;
            source_traits.push(
                match super::super::decl::handles_clause_term(r_after, rest_out, &handles[before..])
                {
                    Some(term) => RoutineTrait::Handles(term),
                    None => RoutineTrait::Unsupported(
                        "method with a `handles` spelling not kept as a term".to_string(),
                    ),
                },
            );
            input = rest_out;
            continue;
        }
        if let Some(r) = keyword("is", r) {
            crate::parser::stmt::decl::malformed_declarator::require_trait_name(r)?;
            let (r, _) = ws(r)?;
            // Parse the trait name (Raku identifier: may include hyphens and
            // apostrophes). A package-qualified type name (`is Path::Map(...)`)
            // is a trait too: it dispatches `trait_mod:<is>` with the type
            // object as a positional, exactly like an unqualified one.
            let (r, trait_name) = parse_qualified_trait_name(r)?;
            let mut source_argument = None;
            let mut source_argument_required = false;
            // Experimental in Rakudo: refused unless the scope said
            // `use experimental :cached` (#16273).
            if trait_name == "cached" && !crate::parser::stmt::simple::experimental_cached_enabled()
            {
                return Err(experimental_cached_error(input));
            }
            if trait_name == "hidden-from-backtrace" {
                source_traits.push(RoutineTrait::Is {
                    name: trait_name.to_string(),
                    argument: None,
                });
                is_hidden_from_backtrace = true;
                input = r;
                continue;
            }
            if trait_name == "export" {
                is_export = true;
                let (r2, tags) = parse_export_trait_tags(r)?;
                source_traits.push(RoutineTrait::Is {
                    name: trait_name.to_string(),
                    argument: (!tags.is_empty()).then(|| TraitArgument::ExportTags(tags.clone())),
                });
                if tags.is_empty() {
                    if !export_tags.iter().any(|t| t == "DEFAULT") {
                        export_tags.push("DEFAULT".to_string());
                    }
                } else {
                    for tag in tags {
                        if !export_tags.iter().any(|t| t == &tag) {
                            export_tags.push(tag);
                        }
                    }
                }
                input = r2;
                continue;
            } else if trait_name == "test-assertion" {
                is_test_assertion = true;
                // Also queue it as a custom trait so a user-defined
                // `trait_mod:<is>(Routine:D, :$test-assertion!)` (e.g. the real
                // `Test.rakumod`) gets a chance to run, in addition to mutsu's
                // own builtin handling of the flag above.
                custom_traits.push((trait_name.to_string(), None));
            } else if trait_name == "rw" {
                is_rw = true;
            } else if trait_name == "raw" {
                is_raw = true;
            } else if trait_name == "looser" || trait_name == "tighter" || trait_name == "equiv" {
                // A precedence trait leaves its name as a placeholder, which
                // the prefix-`looser` parse check reads. It must not clobber
                // an explicit `is assoc<...>` written before it:
                // `is assoc<list> is equiv(&[~])` stays list-associative, as
                // in rakudo (OneSeq's `[>>>] @a, @b`).
                if associativity
                    .as_deref()
                    .is_none_or(|a| matches!(a, "looser" | "tighter" | "equiv"))
                {
                    associativity = Some(trait_name.to_string());
                }
            } else if trait_name == "DEPRECATED" {
                // Will capture parenthesized arg below
                custom_traits.push(("DEPRECATED".to_string(), None));
            } else if let Some(mark) = crate::ast::routine_trait::core_mark(trait_name) {
                custom_traits.push((mark.to_string(), None));
            } else if trait_name != "assoc"
                && trait_name != "equiv"
                && trait_name != "tighter"
                && trait_name != "looser"
                && trait_name != "hidden-from-backtrace"
            {
                // Placeholder — will be updated with arg below if present
                custom_traits.push((trait_name.to_string(), None));
            }
            let adjacent = r;
            let (mut r, _) = ws(r)?;
            if r.starts_with('<') {
                let (r2, arg) = parse_trait_angle_arg(r)?;
                source_argument = Some(TraitArgument::Words(arg.clone()));
                if trait_name == "assoc" {
                    associativity = Some(arg);
                } else if trait_name == "tighter" || trait_name == "looser" || trait_name == "equiv"
                {
                    precedence_trait = Some((trait_name.to_string(), arg));
                } else if trait_name == "DEPRECATED" {
                    // `is DEPRECATED<msg>` — set the deprecation message
                    if let Some(pos) = custom_traits.iter().position(|(t, _)| t == "DEPRECATED") {
                        custom_traits[pos] = (format!("DEPRECATED:{}", arg), None);
                    }
                } else if let Some(pos) = custom_traits.iter().rposition(|(t, _)| t == trait_name) {
                    // Angle-bracket arguments are literal strings.  Keep them
                    // in the same custom-trait slot as parenthesized
                    // arguments so traits such as `is symbol<localtime>` can
                    // reach NativeCall registration.
                    // A multi-word `<a b>` is a word list, exactly as the
                    // expression `<a b>` is (`is also<a b>`).
                    let words: Vec<&str> = arg.split_whitespace().collect();
                    custom_traits[pos].1 = Some(if words.len() > 1 {
                        crate::ast::Expr::ArrayLiteral(
                            words
                                .into_iter()
                                .map(|w| {
                                    crate::ast::Expr::Literal(crate::ast::Literal::str(
                                        w.to_string(),
                                    ))
                                })
                                .collect(),
                        )
                    } else {
                        crate::ast::Expr::Literal(crate::ast::Literal::str(arg))
                    });
                }
                r = r2;
            } else if let Some((r2, arg)) = crate::parser::stmt::class::circumfix_argument(adjacent)
                && let Some(pos) = custom_traits.iter().rposition(|(t, _)| t == trait_name)
            {
                source_argument = Some(TraitArgument::Parentheses(arg.clone()));
                custom_traits[pos].1 = Some(arg);
                input = r2;
                source_traits.push(RoutineTrait::Is {
                    name: trait_name.to_string(),
                    argument: source_argument,
                });
                continue;
            }
            // Parse optional parenthesized trait args: is export(:DEFAULT), is equiv(&prefix:<+>)
            if r.starts_with('(') {
                let Some((paren_content, after)) = crate::parser::heredoc_timing::parenthesized(r)
                else {
                    return Err(PError::expected("closing ')' of a trait argument"));
                };
                if !matches!(trait_name, "tighter" | "looser" | "equiv" | "assoc") {
                    super::param_validate::refuse_broken_argument(&r[1..])?;
                }
                r = after;
                // `is rw()`: an empty argument list is no argument (#22962).
                source_argument_required = !paren_content.trim().is_empty();
                if trait_name == "DEPRECATED" {
                    // Extract the deprecation message from parenthesized form
                    // A message that is not a string literal (`$msg`, a call) is
                    // evaluated when the routine is declared: the expression
                    // travels with the trait instead of its source text.
                    let mut computed = None;
                    let mut literal_msg = None;
                    // `is DEPRECATED( "x" )`, `is DEPRECATED("g", "1", "2")`
                    // (#22962): the message is the first item.
                    let content = ws(paren_content).map_or(paren_content, |(r, _)| r);
                    if let Ok((after, expr)) = expression(content)
                        && ws(after).is_ok_and(|(tail, _)| tail.is_empty() || tail.starts_with(','))
                    {
                        match &expr {
                            crate::ast::Expr::Literal(v) if v.as_str().is_some() => {
                                literal_msg = v.as_str().map(str::to_string);
                            }
                            _ => computed = Some(expr.clone()),
                        }
                        source_argument = Some(TraitArgument::Parentheses(expr));
                    }
                    let msg = paren_content.trim();
                    if literal_msg.is_none()
                        && computed.is_none()
                        && let Some(quote) = msg.chars().next().filter(|c| matches!(c, '\'' | '"'))
                        && !msg[1..].contains(quote)
                    {
                        // `is DEPRECATED(')`
                        let (dba, goal) = match quote {
                            '"' => ("double quotes", "'\"'"),
                            _ => ("single quotes", "\"'\""),
                        };
                        return Err(crate::parser::primary::fail_goal_error(
                            dba,
                            goal,
                            crate::parser::primary::current_line_number(paren_content),
                            Some(&r[r.len()..]),
                        ));
                    }
                    // Strip surrounding quotes from the message
                    let msg = if let Some(literal) = literal_msg.as_deref() {
                        literal
                    } else if (msg.starts_with('"') && msg.ends_with('"'))
                        || (msg.starts_with('\'') && msg.ends_with('\''))
                    {
                        &msg[1..msg.len() - 1]
                    } else {
                        msg
                    };
                    // Replace the plain "DEPRECATED" with "DEPRECATED:msg"
                    if let Some(pos) = custom_traits.iter().position(|(t, _)| t == "DEPRECATED") {
                        custom_traits[pos] = match computed {
                            Some(expr) => ("DEPRECATED".to_string(), Some(expr)),
                            None => (format!("DEPRECATED:{}", msg), None),
                        };
                    }
                } else if trait_name == "tighter" || trait_name == "looser" || trait_name == "equiv"
                {
                    // Extract the reference operator from parenthesized form.
                    // Traits apply in order, so a later precedence trait
                    // replaces an earlier one, as in rakudo.
                    let ref_op = paren_content.trim().to_string();
                    // A term naming the routine (`is tighter(T)`) names it by
                    // the value it computes at parse time (#21262).
                    let ref_op = super::trait_target_value::evaluated_precedence_target(&ref_op)
                        .unwrap_or(ref_op);
                    // `is equiv('+')` names the operator by its symbol, as
                    // `is equiv<+>` does.
                    let quoted = ['\'', '"'].iter().find_map(|&quote| {
                        ref_op
                            .strip_prefix(quote)?
                            .strip_suffix(quote)
                            .filter(|symbol| !symbol.contains([quote, '\\', '$', '{']))
                    });
                    if let Some(symbol) = quoted {
                        source_argument = Some(TraitArgument::Words(symbol.to_string()));
                        precedence_trait = Some((trait_name.to_string(), symbol.to_string()));
                    } else {
                        source_argument = Some(TraitArgument::Operator(ref_op.clone()));
                        precedence_trait = Some((trait_name.to_string(), ref_op));
                    }
                } else if trait_name == "assoc" {
                    // `is assoc('non')` / `is assoc("left")` — parenthesized string form
                    let value = paren_content.trim();
                    let value = if (value.starts_with('\'') && value.ends_with('\''))
                        || (value.starts_with('"') && value.ends_with('"'))
                    {
                        &value[1..value.len() - 1]
                    } else {
                        value
                    };
                    associativity = Some(value.to_string());
                    source_argument = Some(TraitArgument::Parentheses(crate::ast::Expr::Literal(
                        crate::ast::Literal::str(value.to_string()),
                    )));
                } else {
                    // For custom traits, parse the parenthesized content as an expression
                    let paren_content = paren_content.trim();
                    if !paren_content.is_empty()
                        && let Ok((after, expr)) = expression(paren_content)
                    {
                        // A trait argument may be a comma-separated expression
                        // list (`is memoized(%cache, &keyer)` or the documented
                        // `is native('foo', v1)` form). `expression` parses only
                        // the first item, so re-parse the whole content as a
                        // parenthesized list whenever another item follows.
                        let expr = if after.trim_start().starts_with(',') {
                            let wrapped = format!("({paren_content})");
                            match expression(&wrapped) {
                                Ok((_, list_expr)) => list_expr,
                                Err(_) => expr,
                            }
                        } else {
                            expr
                        };
                        // A comment may close the argument (`'c' #`( c )`).
                        let after = ws(after).map_or(after, |(r, _)| r);
                        if after.is_empty() || after.starts_with(',') {
                            source_argument = Some(TraitArgument::Parentheses(expr.clone()));
                        }
                        // Update the last custom trait entry with the parsed argument
                        if let Some(pos) = custom_traits.iter().rposition(|(t, _)| t == trait_name)
                        {
                            custom_traits[pos].1 = Some(expr);
                        }
                    }
                }
            }
            input = r;
            if source_argument_required && source_argument.is_none() {
                source_traits.push(RoutineTrait::Unsupported(format!(
                    "routine trait `{trait_name}` argument"
                )));
                continue;
            }
            source_traits.push(RoutineTrait::Is {
                name: trait_name.to_string(),
                argument: source_argument,
            });
            continue;
        }
        // `will prefix { ... }`: `trait_mod:<will>($routine, { ... }, :prefix)`
        // (#22962).
        if let Some((r_after, phase, block)) = routine_will_trait(r)? {
            custom_traits.push(crate::ast::routine_trait::will_entry(&phase, block.clone()));
            source_traits.push(RoutineTrait::Will { phase, block });
            input = r_after;
            continue;
        }
        if let Some((r_after, name, role)) = does_clause(r)? {
            source_traits.push(RoutineTrait::Parent {
                kind: crate::ast::routine_trait::ParentKind::Does,
                name: name.to_string(),
                args: None,
            });
            custom_traits.push(crate::ast::routine_trait::does_entry(name, role));
            input = r_after;
            continue;
        }
        if let Some(r) = keyword("returns", r) {
            let (r, _) = ws(r)?;
            let type_start = r;
            let (r, type_name) = parse_trait_type_name(r).map_err(|e| malformed_trait(e, r))?;
            crate::parser::stmt::sub_param::check_invalid_type_smiley(&type_name, type_start)?;
            source_traits.push(RoutineTrait::Returns(type_name.clone()));
            return_type = Some(type_name);
            input = r;
            continue;
        }
        if let Some(r) = keyword("of", r) {
            let (r, _) = ws(r)?;
            let type_start = r;
            let (r, type_name) = parse_trait_type_name(r).map_err(|e| malformed_trait(e, r))?;
            crate::parser::stmt::sub_param::check_invalid_type_smiley(&type_name, type_start)?;
            match source_traits.last_mut() {
                Some(RoutineTrait::Returns(base) | RoutineTrait::Of(base))
                    if !base.contains('[') =>
                {
                    *base = format!("{base}[{type_name}]");
                }
                _ => source_traits.push(RoutineTrait::Of(type_name.clone())),
            }
            // `of` parameterizes a preceding `returns`/role type, e.g.
            // `returns Positional of Int` means return type `Positional[Int]`.
            return_type = Some(match return_type {
                Some(base) if !base.contains('[') => format!("{base}[{type_name}]"),
                _ => type_name,
            });
            input = r;
            continue;
        }
        return Ok((
            r,
            SubTraits {
                source_traits,
                source_spans,
                is_export,
                export_tags,
                is_test_assertion,
                is_rw,
                is_raw,
                is_hidden_from_backtrace,
                return_type,
                associativity,
                custom_traits: custom_traits.clone(),
                precedence_trait,
                handles: handles.clone(),
            },
        ));
    }
}

/// `does TYPE` at `input` as a routine or a parameter takes it: the type as
/// written and the expression that names it. CORE has no candidate for either,
/// so the program declares the `trait_mod:<does>` that takes it (#25008).
// Cost: O(n), n = length of the trait.
pub fn does_clause(input: &str) -> Result<Option<(&str, &str, crate::ast::Expr)>, PError> {
    let Some(Ok((r, _))) = keyword("does", input).map(ws1) else {
        return Ok(None);
    };
    let (rest, _) = parse_trait_type_name(r).map_err(|e| malformed_trait(e, r))?;
    let written = &r[..r.len() - rest.len()];
    let (_, role) = crate::parser::expr::structural_operand(written)?;
    Ok(Some((rest, written, role)))
}

/// `will PHASE BLOCK` at `input`, with the block a plain or a pointy one.
/// `None` when no `will` trait with its block starts there.
// Cost: O(n), n = length of the trait.
fn routine_will_trait(input: &str) -> Result<Option<(&str, String, crate::ast::Expr)>, PError> {
    let Some(Ok((r, _))) = keyword("will", input).map(ws1) else {
        return Ok(None);
    };
    let Ok((r, phase)) = ident(r) else {
        return Ok(None);
    };
    let (r, _) = ws(r)?;
    let (r, block) = if r.starts_with('{') {
        crate::parser::stmt::will_complain::trait_block(r)?
    } else if r.starts_with("->") {
        crate::parser::primary::arrow_lambda_pub(r)?
    } else {
        return Ok(None);
    };
    Ok(Some((r, phase, block)))
}

/// Reject invocant markers (':') in non-method signatures (sub, pointy block).
/// Reject attribute twigil parameters ($!x, $.x, @!a, @.a, %!h, %.h) in sub signatures
/// UNLESS `self` is lexically available — a plain `sub` nested directly in a
/// method/submethod body (with no intervening class/role/grammar/package body)
/// closes over the method's invocant, so it may bind an attributive parameter
/// exactly as the method itself can (#8452).
pub fn reject_attr_params_in_sub(params: &[ParamDef]) -> Result<(), PError> {
    if super::super::simple::self_available() {
        return Ok(());
    }
    for p in params {
        // $! is the error variable, not an attribute; only reject $!name (attribute twigil)
        if (p.name.starts_with('!') && p.name != "!") || p.name.starts_with('.') {
            let variable = format!("${}", p.name);
            let msg = format!(
                "X::Syntax::NoSelf: Variable {} used where no 'self' is available",
                variable
            );
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert(
                "message",
                crate::ast::compile_error::ErrAttr::str(format!(
                    "Variable {} used where no 'self' is available",
                    variable
                )),
            );
            attrs.insert(
                "variable",
                crate::ast::compile_error::ErrAttr::str(variable),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                Symbol::intern("X::Syntax::NoSelf"),
                attrs,
            );
            return Err(PError::fatal_with_exception(msg, Box::new(ex)));
        }
    }
    Ok(())
}

pub fn reject_invocant_in_sub(params: &[ParamDef]) -> Result<(), PError> {
    if params.iter().any(|p| p.is_invocant) {
        return Err(invocant_not_allowed_error());
    }
    Ok(())
}

/// A `:` invocant marker outside a method signature (a plain `sub`, or a
/// pointy block / lambda — `-> $a: { ... }`): only a method may declare an
/// invocant. Rakudo uses the same wording regardless of which non-method
/// context it was found in.
/// The error for the `:` at `marker` behind a parameter of a block. Rakudo
/// reads a signature there (`-> $x:(Int)`) before it complains.
// Cost: O(n), n = length of that signature.
pub fn invocant_not_allowed_at(marker: &str) -> PError {
    let signature = crate::parser::primary::ident::predicates::balanced_paren_text(&marker[1..]);
    let behind = 1 + signature.map_or(0, |text| text.len());
    invocant_not_allowed_error().or_at(&marker[behind..])
}

pub fn invocant_not_allowed_error() -> PError {
    let text = "Can only use the : invocant marker in the signature for a method";
    let msg = format!("X::Syntax::Signature::InvocantNotAllowed: {}", text);
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(text.to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Signature::InvocantNotAllowed"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

/// Where the trait written from `start` up to `end` is (`returns Int`,
/// `is export(:x)`), and the name or type it names: the word after its
/// keyword.
// Cost: O(n), n = length of the trait's source.
fn trait_spans(start: &str, end: &str) -> crate::ast::parsed::TraitSpans {
    let text = start[..start.len().saturating_sub(end.len())].trim_end();
    let whole = crate::parser::primary::source_span(start, &start[text.len()..]);
    let keyword_len = text
        .find(|c: char| !(c.is_alphanumeric() || c == '_' || c == '-'))
        .unwrap_or(text.len());
    let after = &text[keyword_len..];
    let name_at = keyword_len + (after.len() - after.trim_start().len());
    let name_len = text[name_at..]
        .find(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '\'' | ':')))
        .unwrap_or(text.len() - name_at);
    let name = if name_at > keyword_len && name_len > 0 {
        crate::parser::primary::source_span(&start[name_at..], &start[name_at + name_len..])
    } else {
        crate::ast::SrcSpan::NONE
    };
    crate::ast::parsed::TraitSpans { whole, name }
}

/// The fatal `X::Experimental` Rakudo raises at compile time for an
/// `is cached` trait outside `use experimental :cached` (#16273).
// Cost: O(1).
pub fn experimental_cached_error(input: &str) -> PError {
    let message =
        "Use of the 'is cached' trait is experimental; please 'use experimental :cached;'";
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.to_string()),
    );
    attrs.insert(
        "feature",
        crate::ast::compile_error::ErrAttr::str("the 'is cached' trait".to_string()),
    );
    attrs.insert(
        "use",
        crate::ast::compile_error::ErrAttr::str("cached".to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Experimental"),
        attrs,
    );
    PError::fatal_with_exception_at(message.to_string(), Box::new(ex), input)
}
