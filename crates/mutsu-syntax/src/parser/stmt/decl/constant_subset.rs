use super::super::super::expr::expression_no_word_logical;
use super::super::super::helpers::{ws, ws1};
use super::super::super::parse_result::{PError, PResult, opt_char};
use super::super::{ident, keyword, qualified_ident};
use super::helpers::{
    parse_export_trait_tags, parse_sigilless_decl_name, register_term_symbol_from_decl_name,
};
use super::parse_statement_modifier;
use crate::ast::{Expr, Stmt};
use crate::parser::fat_arrow::FatArrow;
use crate::parser::stmt::assign::parse_feed_operand;
use crate::symbol::Symbol;

use super::super::sub::parse_type_constraint_expr;

/// Parse `constant` declaration.
pub(in crate::parser::stmt) fn constant_decl(input: &str) -> PResult<'_, Stmt> {
    let rest =
        keyword("constant", input).ok_or_else(|| PError::expected("constant declaration"))?;
    let (rest, _) = ws1(rest)?;
    // `constant => 3` is a pair.
    if rest.starts_with_fat_arrow() {
        return Err(PError::expected("a constant's name"));
    }
    // `constant ($a, $b) = ...` is a syntax error (X::Syntax::Missing)
    if rest.starts_with('(') {
        return Err(missing_initializer_error(input, rest));
    }
    // The name can be $var, @var, %var, &var, or bare identifier.
    let name_input = rest;
    let sigil = rest.as_bytes().first().copied().unwrap_or(0);
    let (rest, name) = if let Some(r) = rest.strip_prefix('\\') {
        let (r, n) = parse_sigilless_decl_name(r)?;
        register_term_symbol_from_decl_name(&n);
        (r, n)
    } else if matches!(sigil, b'$' | b'@' | b'%' | b'&') {
        let prefix = match sigil {
            b'@' => "@",
            b'%' => "%",
            b'&' => "&",
            _ => "",
        };
        let (r, n) = crate::parser::stmt::lexical_var_name(rest)?;
        let name = format!("{prefix}{n}");
        // A `$` constant's compiler name is its bare name (a scalar's env key
        // carries no sigil), but it declares the variable `$x`, never a term
        // `x`: a later `x(...)` still calls the routine `x` (Time::Repeat's
        // exported `constant $hhmm` and its own `my sub hhmm`).
        if sigil != b'$' {
            register_term_symbol_from_decl_name(&name);
        }
        (r, name)
    } else if rest.starts_with('=') && !rest.starts_with("==") {
        // Anonymous `constant = EXPR`: evaluated for its side effects, but
        // bound to no name. Give it a unique hidden name so it cannot collide
        // with another anonymous constant (X::Redeclaration).
        static ANON_CONSTANT_COUNTER: std::sync::atomic::AtomicUsize =
            std::sync::atomic::AtomicUsize::new(0);
        let n = ANON_CONSTANT_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        (rest, format!("__anon_constant_{n}"))
    } else if rest.starts_with("term:<") || rest.starts_with("term:\u{ab}") {
        // `constant term:<♥> = "♥"` defines a term named `♥`, resolvable as a
        // bareword. Parse the operator name (`term:<♥>`) and use its inner
        // symbol (`♥`) as the constant's name, exactly as `constant ♥ = ...`
        // would if `♥` were a legal identifier.
        let (r, full) = parse_sigilless_decl_name(rest)?;
        let inner = full
            .strip_prefix("term:<")
            .and_then(|s| s.strip_suffix('>'))
            .unwrap_or(&full)
            .to_string();
        if inner.starts_with(['$', '@', '%']) {
            crate::parser::stmt::simple::register_user_sigiled_value_term(&inner);
        } else {
            register_term_symbol_from_decl_name(&inner);
        }
        (r, inner)
    } else if ["infix", "prefix", "postfix", "circumfix", "postcircumfix"]
        .iter()
        .any(|category| {
            rest.strip_prefix(category)
                .is_some_and(|r| r.starts_with(":<") || r.starts_with(":\u{ab}"))
        })
    {
        // `constant infix:<plus> = &infix:<+>`: a constant with an operator
        // name. Like rakudo, it declares the name and no operator (#22962).
        parse_sigilless_decl_name(rest)?
    } else {
        // `constant * = 3;` — the declarator is committed by now, so a name
        // that is not an identifier is a definite diagnosis, not a reason to
        // let another statement parser try. rakudo reports exactly the same
        // `X::Syntax::Missing` it uses for the initializer-less form (its
        // `constant` rule never gets past the name to the `=`), which is what
        // the `constant (` guard above already does.
        let (r, n) = ident(rest).map_err(|_| missing_initializer_error(input, rest))?;
        register_term_symbol_from_decl_name(&n);
        (r, n)
    };

    // A constant with a `?` twigil (e.g. `constant $?FILE = ...`) is not
    // implemented; Raku rejects it at compile time with X::Comp::NYI.
    if name.starts_with('?') || name.starts_with("@?") || name.starts_with("%?") {
        return Err(constant_twigil_nyi_error('?'));
    }
    // Record the source sigil so the compiler can distinguish a scalar
    // `constant $x` from a sigilless `constant x` for X::Redeclaration purposes
    // (the VarDecl `name` strips the `$`, so both would otherwise collide).
    let constant = crate::ast::ConstantSigil::from_sigil(sigil);
    let anonymous =
        constant != crate::ast::ConstantSigil::Term && name_input.len() - rest.len() == 1;
    // A constant always has a user-written initializer, so it is marked like
    // any other initialized declaration: `constant z = Nil` must keep its Nil
    // rather than be taken for the synthesized default (re-seeded as `Any`,
    // or — being package-scoped — loaded as a bare `our` redeclaration).
    let (mut rest, _) = ws(rest)?;
    let mut is_export = false;
    let mut export_tags: Vec<String> = Vec::new();
    let mut custom_traits = Vec::new();
    while let Some(after_is) = keyword("is", rest) {
        crate::parser::stmt::decl::malformed_declarator::require_trait_name(after_is)?;
        let (r2, _) = ws1(after_is)?;
        let (r2, trait_name) = ident(r2)?;
        if trait_name != "export" {
            let (after, argument) = user_trait_argument(r2);
            custom_traits.push((
                crate::ast::escape_user_trait(&trait_name).into_owned(),
                argument,
            ));
            rest = ws(after)?.0;
            continue;
        }
        is_export = true;
        let (r3, tags) = parse_export_trait_tags(r2)?;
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
        rest = r3;
    }
    // .= mutating method call: constant foo .= new => constant foo = Mu.new
    if let Some(stripped) = rest.strip_prefix(".=") {
        let (r, _) = ws(stripped)?;
        let (r, method_name) = crate::parser::parse_result::take_while1(r, |c: char| {
            c.is_alphanumeric() || c == '_' || c == '-'
        })
        .map_err(|_| PError::malformed("mutator method call", r))?;
        let method_name = method_name.to_string();
        let r_before_ws = r;
        let (r, _) = ws(r)?;
        // Parse optional args (parenthesized, colon-form, or fake-infix adverbs)
        let (r, args) = if let Some(inner) = r.strip_prefix('(') {
            let r = inner;
            let (r, _) = ws(r)?;
            let (r, args) = crate::parser::primary::parse_call_arg_list(r)?;
            let (r, _) = ws(r)?;
            let r = r.strip_prefix(')').ok_or_else(|| PError::expected(")"))?;
            (r, args)
        } else if r_before_ws.starts_with(':') && !r_before_ws.starts_with("::") {
            crate::parser::stmt::assign::parse_colon_args(r_before_ws)?
        } else if r.starts_with(':') && !r.starts_with("::") {
            super::helpers::parse_fake_infix_adverbs(r)?
        } else {
            (r, Vec::new())
        };
        let expr = crate::ast::Expr::MethodCall {
            target: Box::new(crate::ast::Expr::BareWord("Mu".to_string())),
            name: crate::symbol::Symbol::intern(&method_name),
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        };
        let (r, _) = ws(r)?;
        // Leave a trailing `;` for the caller: `my_decl_dispatch.rs`'s "my
        // constant" branch applies `parse_statement_modifier` to this
        // function's returned remainder, which itself checks for a leading
        // `;` to know the statement is already terminated (no modifier
        // possible). Consuming it here first made that check see the NEXT
        // line's content instead and misparse a following `if`/`unless`/...
        // statement as a dangling modifier condition
        // (`todo/tickets/cbor-simple-typed-array-and-diagnostic-format-gaps.md`).
        // A bare top-level `constant ...;` (no `my`) still parses fine: the
        // statement-list driver skips a leftover `;` between statements
        // generically (`stmt_list_with_mode`'s own `while input.starts_with(';')`
        // loop).
        return Ok((
            r,
            Stmt::VarDecl {
                marks: Default::default(),
                anonymous,
                name,
                expr,
                type_constraint: None,
                is_state: false,
                is_our: true,
                is_dynamic: false,
                is_export,
                export_tags: export_tags.clone(),
                custom_traits,
                constant: Some(constant),
                bind: None,
                has_initializer: true,
                where_constraint: None,
            },
        ));
    }
    if rest.starts_with('=') || rest.starts_with("::=") || rest.starts_with(":=") {
        let bound = !rest.starts_with('=');
        let rest = if let Some(stripped) = rest.strip_prefix("::=") {
            stripped
        } else if let Some(stripped) = rest.strip_prefix(":=") {
            stripped
        } else {
            &rest[1..]
        };
        let (rest, _) = ws(rest)?;
        let expr_input = rest;
        let what = if bound { "binding" } else { "initializer" };
        let (rest, expr) = parse_feed_operand(rest)
            .map_err(|err| super::my_decl_assign::unreadable_value(what, err, expr_input))?;
        crate::parser::heredoc_timing::check_constant(expr_input, rest, &expr)?;
        // `constant TAGS = |(:a, :b)`: the tags an `is export(TAGS)` names,
        // read from the colon pairs as written, before a parse-time run puts
        // their value in the expression's place.
        let tag_keys = colon_pair_keys(&expr);
        // `constant @l = <a b>`: the words an enum body naming the constant
        // reads at parse time (#22121).
        if !anonymous
            && matches!(
                constant,
                crate::ast::ConstantSigil::Term | crate::ast::ConstantSigil::Array
            )
            && let Some(words) = super::enum_decl::static_list_words(&expr)
        {
            super::super::simple::register_static_list_constant(&name, words);
        }
        // An operator's code reference, which a precedence trait naming the
        // constant reads without a run (#21549).
        if constant == crate::ast::ConstantSigil::Term
            && !anonymous
            && let crate::ast::Expr::CodeVar(op) = &expr
            && crate::op_prec::split_op_name(op).is_some()
        {
            super::super::simple::register_operator_constant(&name, format!("&{op}"));
        }
        if constant == crate::ast::ConstantSigil::Term && !anonymous && holds_a_variable(&expr) {
            super::super::simple::note_run_time_term(&name);
        }
        // Asked of the word as written, which a unit with imports keeps as an
        // imported term (`constant T = long` behind `use NativeCall`).
        let names_a_type =
            crate::rakuast::written_word(expr.peel_spelled()).is_some_and(|target| {
                crate::known_types::is_known_type_constraint(target)
                    || crate::c_types::CType::from_type_name(target).is_some()
                    || super::super::simple::is_user_declared_type(target)
            });
        let expr = constant_value_at_parse(expr_input, &name, constant, anonymous, expr)?;
        // Track compile-time string constants for operator name resolution
        if let crate::ast::Expr::Literal(v) = &expr {
            if constant == crate::ast::ConstantSigil::Term && !anonymous && !v.is_nil() {
                super::super::simple::register_literal_constant(&name, v.clone());
            }
            match v.view() {
                crate::ast::LitView::Str(s) => {
                    super::super::simple::register_compile_time_constant(&name, s.to_string());
                }
                crate::ast::LitView::Int(i) => {
                    super::super::simple::register_int_constant(&name, i);
                }
                _ => {}
            }
        } else {
            super::super::simple::note_computed_constant();
        }
        if let Some(keys) = tag_keys {
            super::super::simple::register_export_tag_constant(&name, keys);
        }
        let (rest, _) = ws(rest)?;
        // See the matching comment in the `.=` branch above: do not consume
        // a trailing `;` here, so `parse_statement_modifier` (applied by
        // `my_decl_dispatch.rs`'s "my constant" branch) can still see it.
        // A constant bound to a bare type object is a type alias, not merely a
        // value term. Register it in the parser's type registry now so a
        // lowercase alias (for example `constant time = int64`) is treated as
        // a return type by the compiler's definite-return check below.
        if names_a_type {
            super::super::simple::register_user_type(&name);
        }
        let expr = if bound {
            Expr::spelled(expr, || crate::ast::spelled::Spelling::ConstantBind)
        } else {
            expr
        };
        return Ok((
            rest,
            Stmt::VarDecl {
                marks: Default::default(),
                anonymous,
                name,
                expr,
                type_constraint: None,
                is_state: false,
                is_our: true,
                is_dynamic: false,
                is_export,
                export_tags: export_tags.clone(),
                custom_traits,
                constant: Some(constant),
                bind: None,
                has_initializer: true,
                where_constraint: None,
            },
        ));
    }
    // A `constant` with no `=`/`:=` initializer is a compile-time error
    // (`constant foo;` → X::Syntax::Missing, what => 'initializer').
    Err(missing_initializer_error(input, rest))
}

/// Whether the initializer of a constant is a scalar variable, whose container
/// the constant then is: `constant K = $c`, `constant K = my $ = Int`.
// Cost: O(1).
fn holds_a_variable(initializer: &Expr) -> bool {
    match initializer {
        Expr::Var(name) => !name.starts_with(['?', '*', '!', '.']),
        Expr::DoStmt(stmt) => {
            matches!(&**stmt, Stmt::VarDecl { name, .. } if !name.starts_with(['@', '%', '&']))
        }
        _ => false,
    }
}

/// Bare (no `my`/`our`) `constant` declaration, as dispatched from the
/// top-level `STMT_PARSERS` table. `constant_decl` itself never applies a
/// trailing statement modifier -- that is normally the `my`/`our` wrapper's
/// job (`my_decl_dispatch.rs`/`my_decl_helpers.rs`, called directly, not
/// through this table). The bare form has no such wrapper, so without this
/// it left `if COND`/`unless COND` completely unconsumed after a bare
/// `constant $w = 1 if True;`, and the statement-list driver then tried to
/// parse "if True;" as a brand-new `if` control statement (no block ->
/// `X::Syntax::Missing: Missing block`) instead of a modifier. `constant` is
/// resolved at compile time and (per real raku) evaluates unconditionally
/// regardless of the modifier's condition (see `try_split_decl_modifier`'s
/// `__constant` special case for the `my constant` sibling); this wrapper
/// just needs the modifier's condition CONSUMED so the following statement
/// parses correctly -- `parse_statement_modifier` already drops the
/// condition for a `__constant`-tagged VarDecl.
pub(in crate::parser::stmt) fn constant_stmt(input: &str) -> PResult<'_, Stmt> {
    let (rest, stmt) = constant_decl(input)?;
    parse_statement_modifier(rest, stmt)
}

/// X::Syntax::Missing for a `constant` declaration that has no initializer.
///
/// `input` starts at the declaration, and `rest` is what it leaves. The error
/// is behind the last thing read, ahead of the spaces after it; at the end of
/// a block or of the source it is behind them.
// Cost: O(l), l = length of the declaration.
fn missing_initializer_error(input: &str, rest: &str) -> PError {
    let msg = "Missing initializer on constant declaration".to_string();
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    // rakudo's `X::Syntax::Missing` message IS `Missing {what}`, so `.what` is
    // the whole tail — not just "initializer".
    // `roast/S32-exceptions/misc2.t` matches BOTH `what => /initializer/` (for
    // `constant foo;`) and `what => /constant/` (for `constant * = 3;`) against
    // this same diagnosis, which only the full phrase satisfies. Verified
    // against `raku -e 'constant * = 3;'`.
    attrs.insert(
        "what",
        crate::ast::compile_error::ErrAttr::str("initializer on constant declaration".to_string()),
    );
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Missing"),
        attrs,
    );
    let mut error = PError::fatal_with_exception(msg, Box::new(ex));
    let read = &input[..input.len() - rest.len()];
    error.remaining_len = Some(match rest.chars().next() {
        None | Some('}') => rest.len(),
        _ => input.len() - read.trim_end().len(),
    });
    error
}

/// `constant $?FILE = ...` — a constant declared with a twigil is not yet
/// implemented; Raku rejects it at compile time with X::Comp::NYI.
fn constant_twigil_nyi_error(twigil: char) -> PError {
    let msg = format!(
        "Constants with a '{}' twigil not yet implemented. Sorry.",
        twigil
    );
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "feature",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Comp::NYI"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

/// Parse `subset` declaration.
pub(in crate::parser::stmt) fn subset_decl(input: &str) -> PResult<'_, Stmt> {
    subset_decl_scoped(input, false)
}

/// Refuses a subset of the native type `base`, whose name starts at `at`.
// Cost: as `names_native_type`.
fn refuse_native_base(base: &str, at: &str) -> Result<(), PError> {
    use super::refused_variable::{names_native_type, not_implemented};
    if names_native_type(base) {
        return Err(not_implemented("Subsets of native types", at));
    }
    Ok(())
}

pub(super) fn subset_decl_scoped(input: &str, is_my: bool) -> PResult<'_, Stmt> {
    let rest = keyword("subset", input).ok_or_else(|| PError::expected("subset declaration"))?;
    let (rest, _) = ws1(rest)?;
    let name_start = rest;
    let (rest, name) = crate::parser::stmt::sub::declared_or_known_name(rest)?;
    crate::parser::stmt::class::refuse_pseudo_package(&name, "subset name")?;
    let is_my = is_my || super::super::simple::hides_used_type(&name);
    let mut spans = crate::ast::parsed::TypeDeclSpans {
        name: crate::parser::primary::source_span(name_start, rest),
        ..Default::default()
    };
    // Register the subset as a user-declared type so a later `$x ~~ S` parses `S`
    // as a type term, not the `S///` non-destructive-substitution operator
    // (`~~ S/.../.../` is valid, so the bareword `S` after `~~` is otherwise taken
    // as a substitution — subtypes.t 68). Classes/roles/grammars already do this.
    super::super::simple::register_user_type(&name);
    // TODO: keep the `:ver<>`/`:auth<>` adverbs of the name (`subset
    // S:ver<1> of Int`, #22962); they are read and dropped.
    let (rest, _) = crate::parser::stmt::class::parse_declarator_traits(rest)?;
    let (mut rest, _) = ws(rest)?;
    let mut is_export = false;
    let mut export_tags: Vec<String> = Vec::new();
    let mut custom_traits: Vec<(String, Option<Expr>)> = Vec::new();
    let mut base: Option<String> = None;
    // The rendered trait clauses read so far (`of`, `is export`, `is foo`).
    let mut clauses: u8 = 0;
    // `of Base` and `is trait` may appear in either order before `where`:
    // `subset S of T is export where …` and `subset S is export of T where …`
    // both occur in the wild (Business::CreditCard uses the former). Loop over
    // `of`/`is` until neither matches, so a trait after `of` is not left
    // unparsed (which stranded the following `where …` as a bare statement).
    loop {
        if base.is_none()
            && let Some(r) = keyword("of", rest)
        {
            let of_start = rest;
            let (r, _) = ws1(r)?;
            let type_start = r;
            let (r, b) = parse_type_constraint_expr(r).ok_or_else(|| PError::expected("type"))?;
            crate::parser::stmt::sub_param::check_invalid_type_smiley(&b, type_start)?;
            refuse_native_base(&b, type_start)?;
            let type_end = &type_start[type_start[..type_start.len() - r.len()].trim_end().len()..];
            spans.of = crate::ast::parsed::TraitSpans {
                whole: crate::parser::primary::source_span(of_start, type_end),
                name: crate::parser::primary::source_span(type_start, type_end),
            };
            let (r, _) = ws(r)?;
            base = Some(b);
            spans.order.of = clauses;
            clauses = clauses.saturating_add(1);
            rest = r;
            continue;
        }
        if let Some((r, block)) = super::super::will_complain::clause(rest, "a subset")? {
            custom_traits.push(crate::ast::routine_trait::will_entry(
                crate::ast::will_complain::COMPLAIN,
                block,
            ));
            clauses = clauses.saturating_add(1);
            rest = r;
            continue;
        }
        if let Some(r) = keyword("is", rest) {
            let is_start = rest;
            crate::parser::stmt::decl::malformed_declarator::require_trait_name(r)?;
            let (r, _) = ws1(r)?;
            let name_start = r;
            let (r, trait_name) = ident(r)?;
            if trait_name == "export" {
                is_export = true;
                spans.order.export = clauses;
                clauses = clauses.saturating_add(1);
                let (r2, tags) = parse_export_trait_tags(r)?;
                let end = &is_start[is_start[..is_start.len() - r2.len()].trim_end().len()..];
                spans.export = crate::ast::parsed::TraitSpans {
                    whole: crate::parser::primary::source_span(is_start, end),
                    name: crate::parser::primary::source_span(name_start, r),
                };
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
                let (r2, _) = ws(r2)?;
                rest = r2;
            } else {
                // Any other trait is a user `trait_mod:<is>` candidate,
                // optionally with an argument: `is foo`, `is foo(1)`.
                let (r, argument) = user_trait_argument(r);
                custom_traits.push((trait_name, argument));
                clauses = clauses.saturating_add(1);
                let (r, _) = ws(r)?;
                rest = r;
            }
            continue;
        }
        break;
    }
    let base_is_explicit = base.is_some();
    let base = base.unwrap_or_else(|| "Any".to_string());
    let (rest, predicate) = if let Some(r) = keyword("where", rest) {
        let (r, _) = ws(r)?;
        crate::parser::decl_doc::note_subset_condition(r);
        let (r, pred) = expression_no_word_logical(r)?;
        crate::parser::stmt::sub_param::where_constraint::refuse_double_closure(&pred)?;
        // A subset has one condition.
        let (second, _) = ws(r)?;
        if keyword("where", second).is_some() {
            return Err(PError::fatal_at(
                "Confused. Two terms in a row".to_string(),
                second,
            ));
        }
        (r, Some(pred))
    } else {
        (rest, None)
    };
    let mut declaration = Stmt::SubsetDecl {
        spans: Some(Box::new(spans)),
        name: Symbol::intern(&name),
        base,
        base_is_explicit,
        predicate,
        version: super::super::simple::current_language_version(),
        is_export,
        export_tags,
        custom_traits,
        is_my,
        decl_id: crate::ast::next_class_decl_id(),
    };
    let (mut rest, _) = ws(rest)?;
    // A loose operator applies to the subset declaration's type object;
    // tighter operators and grouping remain inside the predicate.
    if crate::parser::expr::starts_with_loose_word_logical(rest) {
        let seed = crate::ast::inline_subset_term::expand(declaration);
        let (r, expr) = crate::parser::expr::word_logical_tail_pub(rest, seed)?;
        rest = r;
        declaration = Stmt::Expr(expr);
    }
    let (rest, _) = opt_char(rest, ';');
    Ok((rest, declaration))
}

/// The argument written after `is NAME` of a subset or an enum, if any, and
/// the input after it. An argument that does not parse is dropped.
// Cost: O(n), n = length of the argument.
pub(super) fn user_trait_argument(input: &str) -> (&str, Option<Expr>) {
    if input.starts_with('<')
        && let Ok((after, words)) = crate::parser::helpers::parse_trait_angle_arg(input)
    {
        return (
            after,
            Some(crate::parser::helpers::trait_angle_arg_expr(&words)),
        );
    }
    let (after, parsed) = super::super::class::trait_argument(input);
    let argument = match parsed {
        Ok(Some(crate::ast::routine_trait::TraitArgument::Parentheses(expr))) if !matches!(&expr, Expr::ArrayLiteral(items) if items.is_empty()) => {
            Some(expr)
        }
        _ => None,
    };
    (after, argument)
}

/// Monotonic counter naming each anonymous inline subset uniquely.
static ANON_SUBSET_COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

/// The prefix of the name the parser mints for `subset ::`.
pub const ANON_SUBSET_PREFIX: &str = "__mutsu_anon_subset_";

/// A fresh name for an anonymous `subset ::` (also used when lowering one).
// Cost: O(1).
pub fn mint_anon_subset_name() -> String {
    format!(
        "{ANON_SUBSET_PREFIX}{}",
        crate::anon_names::next_id(crate::anon_names::AnonKind::Subset, &ANON_SUBSET_COUNTER)
    )
}

/// Parse an inline `subset` used as a TERM (an expression yielding the subset's
/// type object), e.g. `$x ~~ (subset :: where Int|Str)` or a named
/// `subset Foo where Int|Str`. `input` starts right after the `subset` keyword.
///
/// Lowered to `do { subset <name> …; <name> }`, reusing the ordinary subset
/// declaration machinery — mutsu already evaluates a subset name in term
/// position to its type object. `::` is the anonymous package name and gets a
/// unique synthesized name. Requires a following `of`/`where` (a bare `subset`
/// term is meaningless) so a stray `subset` bareword still falls through.
pub(in crate::parser) fn inline_subset_term(input: &str) -> PResult<'_, Expr> {
    inline_subset_term_scoped(input, false)
}

/// `anon subset NAME ...` (`input` right after `subset`): the inline subset
/// term, whose type keeps `NAME` (`.^name`) but installs no symbol. As for an
/// `anon class NAME`, the declaration's name carries a unique `\0<id>`
/// suffix, which no source spelling reaches and display drops.
// Cost: O(n), n = length of the declaration.
pub(in crate::parser) fn anon_subset_term(input: &str) -> PResult<'_, Expr> {
    inline_subset_term_scoped(input, true)
}

fn inline_subset_term_scoped(input: &str, anon: bool) -> PResult<'_, Expr> {
    let (rest, _) = ws1(input)?;
    let name_start = rest;
    // Anonymous `::` name (standalone, followed by whitespace), or an explicit
    // (qualified) name.
    let (rest, name) = if let Some(r) = rest.strip_prefix("::")
        && r.starts_with(char::is_whitespace)
    {
        (r, mint_anon_subset_name())
    } else {
        qualified_ident(rest)?
    };
    let mut spans = crate::ast::parsed::TypeDeclSpans {
        name: crate::parser::primary::source_span(name_start, rest),
        ..Default::default()
    };
    let (rest, _) = ws(rest)?;
    // Require `of` and/or `where` so a bare `subset` word is not misread as a term.
    if keyword("of", rest).is_none() && keyword("where", rest).is_none() {
        return Err(PError::expected("inline subset term"));
    }
    let name = if anon {
        if !name.starts_with(ANON_SUBSET_PREFIX) {
            format!("{name}\u{0}{}", crate::ast::next_class_decl_id())
        } else {
            name
        }
    } else {
        super::super::simple::register_user_type(&name);
        name
    };
    let mut rest = rest;
    let mut base: Option<String> = None;
    if let Some(r) = keyword("of", rest) {
        let of_start = rest;
        let (r, _) = ws1(r)?;
        let type_start = r;
        let (r, b) = parse_type_constraint_expr(r).ok_or_else(|| PError::expected("type"))?;
        crate::parser::stmt::sub_param::check_invalid_type_smiley(&b, type_start)?;
        refuse_native_base(&b, type_start)?;
        let type_end = &type_start[type_start[..type_start.len() - r.len()].trim_end().len()..];
        spans.of = crate::ast::parsed::TraitSpans {
            whole: crate::parser::primary::source_span(of_start, type_end),
            name: crate::parser::primary::source_span(type_start, type_end),
        };
        let (r, _) = ws(r)?;
        base = Some(b);
        rest = r;
    }
    let base_is_explicit = base.is_some();
    let base = base.unwrap_or_else(|| "Any".to_string());
    let (rest, predicate) = if let Some(r) = keyword("where", rest) {
        let (r, _) = ws(r)?;
        let (r, pred) = expression_no_word_logical(r)?;
        crate::parser::stmt::sub_param::where_constraint::refuse_double_closure(&pred)?;
        (r, Some(pred))
    } else {
        (rest, None)
    };
    let decl = Stmt::SubsetDecl {
        spans: Some(Box::new(spans)),
        name: Symbol::intern(&name),
        base,
        base_is_explicit,
        predicate,
        version: super::super::simple::current_language_version(),
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        is_my: false,
        decl_id: crate::ast::next_class_decl_id(),
    };
    Ok((rest, crate::ast::inline_subset_term::expand(decl)))
}

/// The initializer `expr` of the term constant `name`, computed now when the
/// loader takes it, as rakudo computes a constant when its parser reaches the
/// declaration (ADR-20414): the value it gave, or the replay of the unit
/// variables it reached followed by that value. A literal, a type alias (a
/// bare type name, which the compiler resolves as an alias), a variable
/// (whose container the constant binds) and an initializer the loader does
/// not take stay as they are, for the BEGIN-time prologue. A regex is computed
/// like any other value: the RakuAST frontend carries the regex a parse-time
/// run leaves (#20558).
// Cost: O(n) besides the run, n = size of `expr`.
fn constant_value_at_parse(
    input: &str,
    name: &str,
    constant: crate::ast::ConstantSigil,
    anonymous: bool,
    expr: Expr,
) -> Result<Expr, PError> {
    if anonymous
        || name.is_empty()
        || constant != crate::ast::ConstantSigil::Term
        || matches!(
            expr,
            Expr::Literal(_)
                | Expr::BareWord(_)
                | Expr::Var(_)
                | Expr::ArrayVar(_)
                | Expr::HashVar(_)
        )
    {
        return Ok(expr);
    }
    use crate::parser::stmt::simple::{
        UnitBeginValue, restore_unit_effects_seen, take_unit_effects_seen,
    };
    // A constant the loader does not take is a prologue effect of its own
    // (`prologue_effects`), which holds back later `BEGIN`s, never later
    // `use`s: what the declined run noted goes.
    let seen = take_unit_effects_seen();
    restore_unit_effects_seen(seen);
    let run =
        || crate::parser::stmt::simple::run_unit_begin_value(&[Stmt::Expr(expr.clone())], true);
    match crate::parser::stmt::simple::at_line_of(input, run) {
        UnitBeginValue::Ran(value) => Ok(value),
        UnitBeginValue::Failed(message) => Err(PError::fatal_at(message, input)),
        UnitBeginValue::Kept => {
            restore_unit_effects_seen(seen);
            Ok(expr)
        }
    }
}

/// The keys of a constant's value written as colon pairs -- `:a`, `(:a, :b)`,
/// `|(:a, :b)` -- which an `is export(NAME)` trait reads as export tags, as
/// rakudo does when it applies the trait at compile time. `None` for any
/// other value. Only these fixed shapes count, so no subtree is walked.
// Cost: O(n), n = the pairs.
fn colon_pair_keys(mut expr: &Expr) -> Option<Vec<String>> {
    use crate::token_kind::TokenKind;
    while let Expr::Unary {
        op: TokenKind::Pipe,
        expr: inner,
        ..
    }
    | Expr::Grouped(inner) = expr
    {
        expr = inner;
    }
    match expr {
        Expr::ArrayLiteral(items) if !items.is_empty() => {
            items.iter().map(colon_pair_key).collect()
        }
        _ => colon_pair_key(expr).map(|key| vec![key]),
    }
}

/// The key of one `:name` colon pair.
// Cost: O(1).
fn colon_pair_key(expr: &Expr) -> Option<String> {
    let Expr::Binary {
        left,
        op: crate::token_kind::TokenKind::FatArrow,
        form: crate::ast::BinaryForm::ColonPairTrue,
        ..
    } = expr
    else {
        return None;
    };
    let Expr::Literal(key) = left.as_ref() else {
        return None;
    };
    key.as_str().map(str::to_string)
}
