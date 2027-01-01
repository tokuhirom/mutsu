use super::super::super::helpers::{ws, ws1};
use super::super::super::parse_result::{PError, PResult};
use super::super::idents::qualified_ident;
use super::super::{ident, keyword};
use super::destructure::parse_destructuring_decl;
use super::helpers::{
    is_supported_variable_trait, parse_export_trait_tags, register_captured_type,
    register_term_symbol_from_decl_name, strip_variable_trait_smiley,
};
use super::my_decl_assign::my_decl_assign_or_default;
use super::my_decl_dispatch::try_keyword_dispatch;
use super::my_decl_helpers::{
    parse_optional_type_constraint, parse_sigilless_decl, parse_typed_constant, try_dot_twigil_attr,
};
use super::refused_variable::{
    attribute_twigil, refusal, refuse_match_variable, refuse_reserved_shape,
};
use super::unreadable::unreadable_declaration;
use super::{parse_char, proto_decl_scoped};
use crate::ast::{Expr, Stmt};
use crate::parser::fat_arrow::FatArrow;

use super::super::sub::parse_type_constraint_expr;
use super::super::sub_param::{check_invalid_type_smiley, parse_of_type_constraint_chain};

/// The refusal of a declaration rakudo cannot read past its declarator
/// (`Malformed my`).
// Cost: O(1).
pub(super) fn malformed_scope(scope_name: &str, at: &str) -> PError {
    PError::malformed(scope_name, at)
}

/// State accumulated during `my_decl_inner` that is passed to the
/// assignment/binding continuation in `my_decl_assign`.
pub(super) struct MyDeclState {
    /// What the arguments of an `of TYPE` declare.
    pub hoisted: Vec<(usize, Stmt)>,
    pub apply_modifier: bool,
    pub is_state: bool,
    pub is_our: bool,
    pub name: String,
    pub anonymous: bool,
    pub is_array: bool,
    pub is_hash: bool,
    pub type_constraint: Option<String>,
    pub shape_dims: Option<Vec<Expr>>,
    pub has_dynamic_trait: bool,
    pub has_export_trait: bool,
    pub export_tags: Vec<String>,
    pub custom_traits: Vec<(String, Option<Expr>)>,
    pub marks: crate::ast::var_marks::VarMarks,
    pub will_phasers: Vec<(crate::ast::PhaserKind, Vec<Stmt>)>,
    pub where_constraint: Option<Box<Expr>>,
}

/// Parse `my`, `our`, or `state` variable declaration.
pub(in crate::parser::stmt) fn my_decl(input: &str) -> PResult<'_, Stmt> {
    let (rest, stmt) = my_decl_inner(input, true)?;
    // If postfix ++ / -- follows, reject from statement-level parsing so the
    // expression parser can handle `state $i++` as PostfixOp(DoStmt(VarDecl)).
    if rest.starts_with("++") || rest.starts_with("--") {
        return Err(PError::expected(
            "statement (postfix operator on declarator requires expression context)",
        ));
    }
    // `my method m() { ... }(5)` calls the method on the spot: the declaration
    // is a term too, and the brackets are its postfix.
    if rest.starts_with('(') && matches!(&stmt, Stmt::MethodDecl { .. }) {
        return Err(PError::expected("statement end after a method declaration"));
    }
    // A declaration with no initializer is a term, so an infix after it
    // applies to the declared variable: `my $*dyn //* 42` (Operator::DynvarOr),
    // `my $x // 5`, `my $s ?? 1 !! 2`. Leave the statement to the expression
    // parser, which reads the declarator as a term, as it does inside parens.
    let after = rest.trim_start_matches([' ', '\t']);
    // So does a comma, which makes the statement a list (`my $x, my $y`).
    if matches!(&stmt, Stmt::VarDecl { has_initializer: false, .. })
        && (infix_follows_declarator(after) || ws(after)?.0.starts_with(','))
        // A leftward feed into the declaration stays a declaration statement.
        && !after.starts_with("<==")
    {
        return Err(PError::expected(
            "statement (infix operator on declarator requires expression context)",
        ));
    }
    // `my $x, my @y` is one list of declarations; with any other item after it
    // (`my $x, 5`, `my ($a, $b), 5`), or none (`my $x,`), the declaration is a
    // term of an ordinary list.
    if is_bare_declaration(&stmt) && list_comma_follows(rest) {
        let (rest, stmt) = super::parse_comma_chained_decls(rest, stmt, true)?;
        if list_comma_follows(rest) {
            return Err(PError::expected(
                "statement (a list that starts with a declaration requires expression context)",
            ));
        }
        return super::parse_statement_modifier(rest, stmt);
    }
    Ok((rest, stmt))
}

/// Whether `stmt` declares variables and gives them no value: `my $x`,
/// `my ($x, @y)`.
// Cost: O(1).
pub(in crate::parser::stmt) fn is_bare_declaration(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::VarDecl {
            has_initializer, ..
        } => !has_initializer,
        Stmt::GroupDecl(_) => true,
        Stmt::Ast(node) => matches!(
            node.as_ref(),
            crate::ast::parsed::ParsedStmt::SignatureDecl(decl) if decl.init.is_none()
        ),
        _ => false,
    }
}

/// Whether a `,` follows, and not a `,,`.
// Cost: O(w), w = whitespace before it.
fn list_comma_follows(rest: &str) -> bool {
    ws(rest).is_ok_and(|(r, _)| r.starts_with(',') && !r.starts_with(",,"))
}

/// Whether `after` (the text right after a declaration with no initializer)
/// starts with an infix or postfix that applies to the declared variable:
/// `my $x // 5`, `my $c .. 2`, `my $c.()`, `my $c ∪= 2`, `my $c eq 2`,
/// `my $c R+= 2` (#22962).
// Cost: O(w), w = bytes of the leading word.
pub(in crate::parser::stmt) fn infix_follows_declarator(after: &str) -> bool {
    if after.starts_with([
        '/', '?', '|', '&', '+', '-', '*', '~', '<', '>', '!', '^', '%', '.', '»', '«',
    ]) {
        return true;
    }
    let Some(first) = after.chars().next() else {
        return false;
    };
    if !first.is_ascii() {
        return !first.is_alphanumeric() && !first.is_whitespace();
    }
    let word: String = after
        .chars()
        .take_while(|c| c.is_alphanumeric() || *c == '_' || *c == '-')
        .collect();
    // A meta-prefixed infix: `R+=`, `Z+=`, `X~`.
    if word.len() == 1 && matches!(first, 'R' | 'Z' | 'X') {
        return after[1..].starts_with(|c: char| !c.is_whitespace() && !c.is_alphanumeric());
    }
    !word.is_empty()
        && word != "does"
        && after[word.len()..].starts_with(char::is_whitespace)
        && crate::core_infix_names::rakudo_declares_infix(&word)
}

/// Parse a `my`/`our`/`state` declaration in expression context (no statement modifier).
/// This avoids consuming semicolons via `parse_statement_modifier` when called from
/// within an expression (e.g., colon-arg: `@a.push: my \p = expr;`).
pub(in crate::parser::stmt) fn my_decl_expr(input: &str) -> PResult<'_, Stmt> {
    my_decl_inner(input, false)
}

pub(super) fn my_decl_inner(input: &str, apply_modifier: bool) -> PResult<'_, Stmt> {
    let (rest, stmt) = my_decl_unnoted(input, apply_modifier)?;
    // The declaration is in the current scope from here on, at any depth of
    // the statement (`if my $x = ...`), for a parse-time `BEGIN` after it
    // (ADR-18342 amendment 1).
    crate::parser::stmt::simple::begin_scope_vars::note_declaration(&stmt);
    Ok((rest, stmt))
}

fn my_decl_unnoted(input: &str, apply_modifier: bool) -> PResult<'_, Stmt> {
    let mut hoisted = Vec::new();
    let (rest, stmt) = my_decl_hoisting(input, apply_modifier, &mut hoisted)?;
    if hoisted.is_empty() {
        return Ok((rest, stmt));
    }
    // `my Positional[my class X1 { }] $t`: the packages declared in the type's
    // arguments are declared ahead of the variable.
    Ok((
        rest,
        crate::parser::stmt::control::parsed_block::finish_total(
            crate::ast::parsed::ParsedStmt::TypeArgDecl {
                decls: hoisted,
                decl: Box::new(stmt),
            },
        ),
    ))
}

/// [`my_decl_unnoted`], collecting the package declarations written as type
/// arguments of the declaration's type into `hoisted`.
fn my_decl_hoisting<'a>(
    input: &'a str,
    apply_modifier: bool,
    hoisted: &mut Vec<(usize, Stmt)>,
) -> PResult<'a, Stmt> {
    let is_state = keyword("state", input).is_some();
    let is_our = keyword("our", input).is_some();
    let rest = keyword("my", input)
        .or_else(|| keyword("our", input))
        .or_else(|| keyword("state", input))
        .ok_or_else(|| PError::expected("my/our/state declaration"))?;
    // If the keyword is immediately followed by `=>`, it's being used as a
    // pair key (e.g., `(my => 1)`). Refuse to parse it as a declaration so
    // that the caller can fall back to treating it as a bareword.
    if rest.quotes_word_before() {
        return Err(PError::expected("my/our/state declaration"));
    }
    // A sigil needs no whitespace to separate it from the declarator: `my@i = 1, 2` is a
    // declaration, and so is `<a b>[my$i = 0]`. Anything else — `my enum`, `my Int $x` —
    // still needs the space, and `my(...)` stays a call to a keyword-named sub.
    let (mut rest, _) = if rest.starts_with(['$', '@', '%', '&']) {
        (rest, ())
    } else {
        ws1(rest)?
    };

    super::super::sub_param::refuse_type(rest)?;

    // my enum Foo <...>
    // my Array enum Foo <...>  (typed enum — base type is accepted but currently ignored)
    if let Some(r) = keyword("enum", rest) {
        let (r, _) = ws1(r)?;
        // `my enum <lx ly ux uy>` is an anonymous enum (PDF::Content,
        // LibXML). It has no name to scope, but its keys are lexical: a `my`
        // one installs nothing in the enclosing package.
        if r.starts_with(['<', '(', '\u{ab}']) || r.starts_with("::") {
            let (r, mut stmt) = super::enum_decl::enum_decl(rest)?;
            if let Stmt::EnumDecl { is_my, .. } = &mut stmt {
                *is_my = !is_our;
            }
            return with_same_line_modifier(apply_modifier, (r, stmt));
        }
        let parsed = super::enum_decl::parse_enum_decl_body(r, !is_our)?;
        return with_same_line_modifier(apply_modifier, parsed);
    }
    // Check for `my <Type> enum <Name> ...` (e.g., `my Array enum PageSizes «...»`)
    {
        let saved = rest;
        if let Ok((after_type, _type_name)) = ident(rest)
            // `my token enum { }` declares a token named `enum` (#22962).
            && !matches!(
                _type_name.as_str(),
                "token" | "regex" | "rule" | "method" | "submethod" | "sub" | "multi"
            )
            && let Ok((after_ws, _)) = ws1(after_type)
            && let Some(r) = keyword("enum", after_ws)
            && let Ok((r, _)) = ws1(r)
        {
            let parsed =
                super::enum_decl::parse_enum_decl_body_with_type(r, Some(_type_name), !is_our)?;
            return with_same_line_modifier(apply_modifier, parsed);
        }
        rest = saved;
    }

    // my/our proto ...
    if keyword("proto", rest).is_some() {
        // If proto is followed by a variable sigil (e.g., `my proto $!`),
        // treat it as a regular variable declaration, ignoring proto.
        let after_proto = keyword("proto", rest).unwrap();
        let (after_ws, _) = ws(after_proto)?;
        if after_ws.starts_with('$')
            || after_ws.starts_with('@')
            || after_ws.starts_with('%')
            || after_ws.starts_with('&')
        {
            rest = after_ws;
            // Fall through to normal variable parsing below
        } else {
            return proto_decl_scoped(rest, !is_our, is_our);
        }
    }

    // Try keyword dispatch (typed routines, multi, sub, method, class, etc.)
    if let Some(result) = try_keyword_dispatch(rest, is_state, is_our, apply_modifier)? {
        // After a `;` the declaration took (`my subset S of Int; if 1 { }`), a
        // new statement starts.
        let ended = crate::parser::primary::source_tail(rest, result.0)
            .is_some_and(|tail| tail.before().trim_end().ends_with(';'));
        return with_same_line_modifier(apply_modifier && !ended, result);
    }

    // Sigilless variable: my \name = expr / my \name := expr / my \name ::= expr
    if let Some(r) = rest.strip_prefix('\\') {
        return parse_sigilless_decl(
            r,
            is_state,
            is_our,
            None,
            apply_modifier,
            site_ahead_of(input, rest),
        );
    }

    // Handle type capture: my ::a $a
    let (rest, type_constraint) = if rest.starts_with("::")
        && !rest.starts_with("::=")
        && rest[2..]
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_')
    {
        let ident_start = &rest[2..];
        let end = ident_start
            .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
            .unwrap_or(ident_start.len());
        let capture_name = &ident_start[..end];
        register_captured_type(capture_name);
        let tc = format!("::{}", capture_name);
        let r = &ident_start[end..];
        let (r, _) = ws(r)?;
        (r, Some(tc))
    } else {
        (rest, None)
    };

    let scope_name = if is_state {
        "state"
    } else if is_our {
        "our"
    } else {
        "my"
    };
    // Optional type constraint: my Int $x or my Str(Match) $x (coercion type)
    let type_source = rest;
    crate::parser::heredoc_timing::check_type(rest)?;
    if let Some(name) = rest.strip_prefix('&')
        && let Ok((after_name, _)) = ident(name)
        && let Some(error) = crate::parser::stmt::sub::interpolated_bracket_error(after_name)
    {
        return Err(error);
    }
    if let Some((after_type, _)) = parse_type_constraint_expr(rest)
        && crate::parser::stmt::sub_param::smiley_after_type_arguments(rest, after_type).is_some()
        && ws(after_type)?
            .0
            .starts_with(['$', '@', '%', '&', '(', '\\'])
    {
        return Err(malformed_scope(scope_name, rest));
    }
    let (mut rest, mut type_constraint) = if type_constraint.is_some() {
        (rest, type_constraint)
    } else {
        parse_optional_type_constraint(rest)?
    };
    if let Some(tc) = &type_constraint
        && let Some((decls, spelled)) = super::type_arg_decl::hoist(type_source, tc)?
    {
        *hoisted = decls;
        type_constraint = Some(spelled);
    }

    if let Some(tc) = type_constraint.take() {
        let (r, tc) =
            parse_of_type_constraint_chain(rest, tc).ok_or_else(|| PError::expected("type"))?;
        type_constraint = Some(tc);
        rest = r;
    }

    // Check for invalid type smileys (e.g. Int:foo)
    if let Some(tc) = &type_constraint {
        check_invalid_type_smiley(tc, type_source)?;
    }

    // my <Type> constant <name> = <expr>
    if keyword("constant", rest).is_some() {
        return parse_typed_constant(rest, type_constraint, is_our, apply_modifier);
    }

    // Sigilless variable after type: my Int \name = expr / my Int \name := expr / ::=
    if let Some(r) = rest.strip_prefix('\\') {
        return parse_sigilless_decl(
            r,
            is_state,
            is_our,
            type_constraint,
            apply_modifier,
            site_ahead_of(input, rest),
        );
    }

    // A slang's `sigilless-variable` token (Slang::Nogil, Slang::Emoji): `my NAME`
    // declares the variable exactly as `my \NAME` does.
    if crate::parser::stmt::simple::sigilless_variable_len(rest)?.is_some() {
        return parse_sigilless_decl(
            rest,
            is_state,
            is_our,
            type_constraint,
            apply_modifier,
            site_ahead_of(input, rest),
        );
    }

    // Signature-literal destructuring bind: `my :($a, $b) := expr`. The `:(...)`
    // is a Signature literal; for positional targets it binds exactly like
    // `my ($a, $b) := expr`, so strip the leading `:` and reuse the
    // destructuring parser.
    if let Some(after_colon) = rest.strip_prefix(':')
        && after_colon.starts_with('(')
    {
        super::signature_literal::require_binding(rest, after_colon)?;
        return parse_destructuring_decl(
            after_colon,
            is_state,
            is_our,
            type_constraint,
            apply_modifier,
        );
    }

    // Destructuring: my ($a, $b) = expr  or  my Int:D ($x = 5)
    if rest.starts_with('(') {
        // `my foo(3)`: tight behind a type, the brackets hold the type it
        // coerces from, and it was not read as one.
        let before = &input[..input.len() - rest.len()];
        if type_constraint.is_some() && !before.ends_with(char::is_whitespace) {
            return Err(unreadable_declaration(scope_name, type_source));
        }
        if type_constraint.is_some() {
            super::unreadable::refuse_undeclared_type(scope_name, type_source)?;
        }
        return crate::parser::unclosed::bracketed(
            crate::parser::unclosed::MALFORMED_PARAMETER,
            rest,
            || parse_destructuring_decl(rest, is_state, is_our, type_constraint, apply_modifier),
        );
    }

    // Parse variable
    let sigil = rest.as_bytes().first().copied().unwrap_or(0);
    let is_array = sigil == b'@';
    let is_hash = sigil == b'%';
    let is_code = sigil == b'&';

    // Handle `our $.name` / `my $.name` — class-level (shared) attributes.
    if let Some(result) = try_dot_twigil_attr(
        rest,
        sigil,
        is_array,
        is_hash,
        is_our,
        is_state,
        &type_constraint,
        apply_modifier,
    )? {
        return Ok(result);
    }

    // A type on a `&` variable parametrizes the Callable it holds: `my Int &f`
    // holds a `Callable[Int]`, a routine returning `Int` (`&f.of` answers
    // `Int`), not an `Int` value (#16439).
    if is_code
        && let Some(tc) = type_constraint.as_mut()
        && !tc.starts_with("::")
    {
        *tc = format!("Callable[{tc}]");
    }

    let prefix = if is_array {
        "@"
    } else if is_hash {
        "%"
    } else if is_code {
        "&"
    } else {
        ""
    };

    let declaration_name_input = rest;
    let (rest, name) = if sigil == b'$' || is_array || is_hash || is_code {
        // Valid to *read* (match captures), but not to declare.
        refuse_match_variable(rest)?;
        super::refused_variable::refuse_error_variable(rest, scope_name)?;
        if sigil == b'$' {
            let after = &rest[1..];
            // `my $<combining mark>a` — an identifier may not open with a
            // combining mark, and Raku reports the declarator itself as
            // malformed rather than blaming the character.
            if after.starts_with(unicode_normalization::char::is_combining_mark) {
                return Err(malformed_scope(scope_name, after));
            }
        }
        // `my $::("foo")` — declaring a variable by an indirect (symbolic) name
        // is illegal. The indirect form is a valid *lookup* as an rvalue/lvalue
        // (`$::("foo")`, parsed elsewhere), but never a declarable name.
        if (sigil == b'$' || is_array || is_hash || is_code) && rest[1..].starts_with("::(") {
            return Err(refusal(
                "X::Syntax::Variable::IndirectDeclaration",
                "Cannot declare a variable by indirect name (use a hash instead?)",
                &[],
                rest,
            ));
        }
        let (r, n) = crate::parser::stmt::lexical_var_name(rest)?;
        // Reject `!`/`?` twigils in `my` scope: `my $!foo` / `my $?FILE` are
        // invalid. Bare special variables (`my $!`, `my $?`) are still allowed.
        if (n.starts_with('!') || n.starts_with('?')) && n.len() > 1 {
            let name = format!("{}{n}", sigil as char);
            if n.starts_with('?') {
                let (message, error) =
                    crate::parser::stmt::sub_param::reserved_twigil(&name, scope_name);
                return Err(PError::fatal_with_exception(message, Box::new(error)));
            }
            return Err(attribute_twigil(&name, scope_name, rest));
        }
        // `my &next = ...` declares a lexical routine that shadows the
        // loop-control keyword of the same name for the rest of the scope.
        if is_code && !n.is_empty() && !n.contains(':') {
            super::super::simple::register_user_sub(&n);
        }
        if is_code
            && let Some((category, symbol)) = n.split_once(":<")
            && let Some(opname) = symbol.strip_suffix('>')
        {
            crate::parser::stmt::sub::refuse_special_form(category, opname).map_err(
                |mut err| {
                    err.remaining_len.get_or_insert(r.len());
                    err
                },
            )?;
        }
        (r, format!("{}{}", prefix, n))
    } else {
        // `my foo = 1`
        return Err(unreadable_declaration(scope_name, rest));
    };
    // A bare sigil consumes exactly one byte; a source name always consumes
    // more, even when it is spelled like an anonymous binding's placeholder.
    let anonymous = declaration_name_input.len() - rest.len() == 1;
    let name = if anonymous && !is_code {
        if is_our {
            return Err(PError::fatal(
                "Cannot declare an anonymous 'our' scoped variable".to_string(),
            ));
        }
        format!("{prefix}{}", crate::ast::anon_state::fresh_declared_name())
    } else {
        name
    };
    let declared_at = declared_site(declaration_name_input, rest);
    let name_end = rest;
    let written_colonpairs = crate::parser::written_name_colonpairs(
        &declaration_name_input[..declaration_name_input.len() - rest.len()],
    );
    let term_decl_name = if sigil == b'$' {
        format!("${name}")
    } else {
        name.clone()
    };
    register_term_symbol_from_decl_name(&term_decl_name);

    // A shape is written tight against the name: the block of
    // `given my %h { ... }` is not one.
    let tight = !rest.starts_with(char::is_whitespace);
    refuse_reserved_shape(declaration_name_input, rest)?;
    let (rest, _) = ws(rest)?;

    // Parse hash key-type parameterization: %h{Str}, %h{Int}, ...
    let (rest, mut hash_key_constraint) = if is_hash && tight {
        let (rest, key_types) = super::shape_suffix::hash_key_types(declaration_name_input, rest)?;
        (ws(rest)?.0, key_types)
    } else {
        (rest, None)
    };

    // Optional shaped-array declaration suffix: my @arr[2;2];
    // `my @a [=] 5` assigns.
    let (rest, shape_dims) = if is_array && rest.starts_with('[') && !rest.starts_with("[=]") {
        let (rest, dims) = super::shape_suffix::array_shape(rest)?;
        (ws(rest)?.0, dims)
    } else {
        (rest, None)
    };

    super::refused_variable::refuse_native_hash(
        declaration_name_input,
        type_constraint.as_deref(),
    )?;

    // Parse variable traits and build the state
    let (rest, mut state) = parse_variable_traits(
        rest,
        declaration_name_input,
        apply_modifier,
        is_state,
        is_our,
        &name,
        is_array,
        is_hash,
        &mut type_constraint,
        shape_dims,
        &mut hash_key_constraint,
    )?;
    if state.where_constraint.is_some() {
        crate::parser::decl_doc::note_constrained_variable(input, rest);
    }
    hoisted.append(&mut state.hoisted);
    state.anonymous = anonymous;
    state.marks.declared_at = declared_at;
    // Rakudo places a worry about the declaration behind its shape and traits.
    let suffix = name_end[..name_end.len() - rest.len()].trim_end();
    if !suffix.trim_start().is_empty() && !suffix.trim_start().starts_with('#') {
        state.marks.declared_at = declared_site(declaration_name_input, &name_end[suffix.len()..]);
    }
    if let Some(written) = written_colonpairs {
        state.marks.name_colonpairs = Some(written.into());
    }

    crate::parser::expr::precedence::term_adverb::refuse_signature(input, rest)?;

    // A colonpair adverb directly on a declaration (`my $x :a`) is illegal —
    // you can't adverb a variable. `:=` (bind) and `::` are not adverbs.
    if let Some(after_colon) = rest.strip_prefix(':')
        && !after_colon.starts_with('=')
        && !after_colon.starts_with(':')
        && after_colon
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_' || c == '!')
    {
        let sigil = if is_array {
            "@"
        } else if is_hash {
            "%"
        } else if is_code {
            "&"
        } else {
            "$"
        };
        let what = format!("{}{}", sigil, name);
        return Err(refusal(
            "X::Syntax::Adverb",
            &format!("You can't adverb {}", what),
            &[("what", &what)],
            rest,
        ));
    }

    // Delegate to assignment/binding handler
    let sigil = state.name.chars().next();
    let assign_op = crate::parser::stmt::assign::parse_compound_assign_op(rest).map(|(_, op)| op);
    let declared = my_decl_assign_or_default(rest, declaration_name_input, state)?;
    if let Some(op) = assign_op {
        // The name carries its sigil unless it is a scalar's.
        let sigil = sigil.filter(|c| matches!(c, '@' | '%' | '&')).or(Some('$'));
        crate::parser::expr::precedence::check_self_referential_assign(input, sigil, op)?;
    }
    Ok(declared)
}

/// The element type and the key type that `is array[int]` on an `@` variable or
/// `is Hash[Int, Str]` on a `%` variable declares, with the text after it;
/// `after` starts behind the name. `None` for any other trait.
// Cost: O(n), n = length of the bracketed text.
fn typed_container_trait<'a>(
    name: &str,
    after: &'a str,
    is_array: bool,
    is_hash: bool,
) -> Option<(&'a str, &'a str, Option<&'a str>)> {
    let (parameters, rest) = after.strip_prefix('[')?.split_once(']')?;
    let is_type = |text: &str| {
        !text.is_empty()
            && text
                .chars()
                .all(|ch| ch.is_alphanumeric() || "_-:".contains(ch))
    };
    if is_array && name == "array" {
        let of = parameters.trim();
        return crate::native_types::is_native_array_element_type(of).then_some((rest, of, None));
    }
    if !is_hash || name != "Hash" {
        return None;
    }
    let (of, key) = match parameters.split_once(',') {
        Some((of, key)) => (of.trim(), Some(key.trim())),
        None => (parameters.trim(), None),
    };
    (is_type(of) && key.is_none_or(is_type)).then_some((rest, of, key))
}

/// Parse variable traits (`is dynamic`, `is export`, `is Type`, etc.),
/// `will leave { ... }`, `of Type`, and `where` constraint.
/// Returns the rest of the input and the accumulated state.
#[allow(clippy::too_many_arguments)]
fn parse_variable_traits<'a>(
    input: &'a str,
    declared: &str,
    apply_modifier: bool,
    is_state: bool,
    is_our: bool,
    name: &str,
    is_array: bool,
    is_hash: bool,
    type_constraint: &mut Option<String>,
    shape_dims: Option<Vec<Expr>>,
    hash_key_constraint: &mut Option<String>,
) -> PResult<'a, MyDeclState> {
    let mut has_dynamic_trait = name.starts_with('*')
        || name.starts_with("@*")
        || name.starts_with("%*")
        || name.starts_with("&*");
    let mut has_export_trait = false;
    let mut hoisted: Vec<(usize, Stmt)> = Vec::new();
    let mut export_tags: Vec<String> = Vec::new();
    let mut custom_traits: Vec<(String, Option<Expr>)> = Vec::new();
    let mut marks = crate::ast::var_marks::VarMarks::default();
    let mut first_type_trait: Option<String> = None;
    let mut rest = {
        let mut r = input;
        while let Some(after_is) = keyword("is", r) {
            crate::parser::stmt::decl::malformed_declarator::require_trait_name(after_is)?;
            let (r2, _) = ws1(after_is)?;
            // Use a `::`-aware parser so a qualified class trait like
            // `my %h is Hash::str` keeps its full name (plain `ident` would
            // truncate it to `Hash`, breaking tied-hash backing).
            let (r2, trait_name) = qualified_ident(r2)?;
            let r2 = strip_variable_trait_smiley(r2);
            // Captured before any whitespace is skipped: `is TraitName<a b>`
            // sugar (for `is TraitName(<a b>)`) requires the `<...>`
            // word-list to be strictly adjacent to the trait name, matching
            // Rakudo (`is TraitName <a b>` with a space is a parse error).
            let r2_immediate = r2;
            if trait_name == "readonly" {
                return Err(PError::from_typed(
                    crate::ast::compile_error::CompileError::unknown_variable_trait(&trait_name),
                ));
            }
            if trait_name == "default" && custom_traits.iter().any(|(t, _)| t == "default") {
                super::duplicate_trait::warn("default", declared);
            }
            let is_builtin = is_supported_variable_trait(&trait_name);
            if is_hash
                && type_constraint.is_none()
                && hash_key_constraint.is_none()
                && (trait_name == "Mix" || trait_name == "MixHash")
            {
                marks.type_from_trait = true;
                *type_constraint = Some(trait_name.clone());
            }
            if trait_name == "dynamic" {
                has_dynamic_trait = true;
                marks.dynamic_trait_pos = u16::try_from(custom_traits.len()).ok();
            }
            if trait_name == "export" {
                if !is_our {
                    return Err(PError::from_typed(
                        crate::ast::compile_error::CompileError::trait_scope(
                            "is",
                            "export",
                            "variable",
                            "my",
                            &["our"],
                        ),
                    ));
                }
                has_export_trait = true;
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
                r = r3;
                continue;
            }
            let (r2, _) = ws(r2)?;
            let is_buf_trait = matches!(trait_name.as_str(), "Buf" | "Blob")
                || super::helpers::is_lowercase_buffer_type(&trait_name);
            let is_list_trait = is_array && trait_name == "List";
            let is_uppercase_start = trait_name
                .chars()
                .next()
                .is_some_and(|c| c.is_ascii_uppercase());
            if is_uppercase_start {
                if let Some(ref outer) = first_type_trait {
                    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
                    attrs.insert(
                        "outer",
                        crate::ast::compile_error::ErrAttr::package(crate::symbol::Symbol::intern(
                            outer,
                        )),
                    );
                    attrs.insert(
                        "inner",
                        crate::ast::compile_error::ErrAttr::package(crate::symbol::Symbol::intern(
                            &trait_name,
                        )),
                    );
                    let msg = format!(
                        "{} not allowed here; variable list already declared with type {}",
                        trait_name, outer
                    );
                    attrs.insert(
                        "message",
                        crate::ast::compile_error::ErrAttr::str(msg.clone()),
                    );
                    let ex = crate::ast::compile_error::CompileError::make_instance(
                        crate::symbol::Symbol::intern("X::Syntax::Variable::ConflictingTypes"),
                        attrs,
                    );
                    return Err(PError::fatal_with_exception(
                        format!("X::Syntax::Variable::ConflictingTypes: {}", msg),
                        Box::new(ex),
                    ));
                }
                first_type_trait = Some(trait_name.clone());
            }
            // `is foo[1,2,3]` on a LOWERCASE trait name is argument sugar, not a
            // type parameterization: it calls the `trait_mod:<is>` candidate for
            // `foo` with a single Array-literal argument, exactly like the
            // explicit `is foo([1,2,3])` spelling (and like the `is foo<a b>`
            // word-list sugar handled below). Only an uppercase name — a real
            // type — parameterizes, as in `is Array[Int]`.
            let mut trait_name = trait_name;
            let mut bracket_arg: Option<Expr> = None;
            // `my @a is array[int]` is `my int @a`, and `my %h is Hash[Int, Str]`
            // is `my Int %h{Str}`; the trait stays for the RakuAST view.
            if type_constraint.is_none()
                && hash_key_constraint.is_none()
                && let Some((after, of, key)) =
                    typed_container_trait(&trait_name, r2, is_array, is_hash)
            {
                let (after, _) = ws(after)?;
                let written = r2[..r2.len() - after.len()].trim_end();
                custom_traits.push((format!("{trait_name}{written}"), None));
                marks.type_from_trait = true;
                *type_constraint = Some(of.to_string());
                if key.is_some() {
                    *hash_key_constraint = key.map(str::to_string);
                }
                r = after;
                continue;
            }
            // The native `array` is a type all the same.
            let r2 = if r2.starts_with('[') && !is_uppercase_start && trait_name != "array" {
                let (r3, arg) = crate::parser::primary::container::array_literal(r2)?;
                let (r3, _) = ws(r3)?;
                bracket_arg = Some(arg);
                r3
            } else if r2.starts_with('[') {
                // Find matching ']', respecting nested brackets
                let mut depth = 0usize;
                let mut end = 0;
                for (i, ch) in r2.char_indices() {
                    match ch {
                        '[' => depth += 1,
                        ']' => {
                            depth -= 1;
                            if depth == 0 {
                                end = i;
                                break;
                            }
                        }
                        _ => {}
                    }
                }
                if end > 0 {
                    let param_text = &r2[1..end]; // content inside [...]
                    trait_name = format!("{}[{}]", trait_name, param_text.trim());
                    let after = &r2[end + 1..];
                    let (after, _) = ws(after)?;
                    after
                } else {
                    r2
                }
            } else {
                r2
            };
            let r2 = strip_variable_trait_smiley(r2);
            let include_in_traits = !is_builtin
                || trait_name == "default"
                || is_buf_trait
                || is_list_trait
                || trait_name.starts_with("array[")
                || is_uppercase_start;
            if let Some(arg) = bracket_arg {
                if include_in_traits {
                    custom_traits.push((
                        crate::ast::escape_user_trait(&trait_name).into_owned(),
                        Some(arg),
                    ));
                }
                r = r2;
            } else if let Some(r3) = r2.strip_prefix('(') {
                let (r3, _) = ws(r3)?;
                // The argument is a whole list: `is env(:sep<:>, :kvsep<=>)`.
                let argument = r3;
                let (r3, trait_arg) = crate::parser::stmt::assign::parse_comma_or_expr(r3)?;
                let trait_arg = match trait_name.as_str() {
                    "default" => super::default_trait::value_at_parse(
                        argument,
                        r3,
                        trait_arg,
                        crate::compile_time_loader::TraitTarget::Variable,
                    )?,
                    _ => trait_arg,
                };
                let (r3, _) = ws(r3)?;
                let (r3, _) = parse_char(r3, ')')?;
                let (r3, _) = ws(r3)?;
                if include_in_traits {
                    custom_traits.push((
                        crate::ast::escape_user_trait(&trait_name).into_owned(),
                        Some(trait_arg),
                    ));
                } else if trait_name == "dynamic" {
                    // `is dynamic(ARG)` sets the flag; the written argument is
                    // kept for the RakuAST view only.
                    marks.dynamic_argument = Some(Box::new(trait_arg));
                }
                r = r3;
            } else if r2_immediate.starts_with('<') {
                let (r3, trait_arg) = crate::parser::primary::angle_list(r2_immediate)?;
                let (r3, _) = ws(r3)?;
                if include_in_traits {
                    custom_traits.push((
                        crate::ast::escape_user_trait(&trait_name).into_owned(),
                        Some(trait_arg),
                    ));
                }
                r = r3;
            } else {
                if include_in_traits {
                    custom_traits.push((
                        crate::ast::escape_user_trait(&trait_name).into_owned(),
                        None,
                    ));
                }
                r = r2;
            }
        }
        r
    };
    let sigil = if is_array {
        '@'
    } else if is_hash {
        '%'
    } else {
        '$'
    };
    marks.imply_element_type(
        sigil,
        &custom_traits,
        type_constraint,
        hash_key_constraint.is_some(),
    );

    // Parse one or more `will <phaser> { ... }` traits
    let mut will_phasers: Vec<(crate::ast::PhaserKind, Vec<Stmt>)> = Vec::new();
    while let Some(after_will) = keyword("will", rest) {
        if let Some((r, block)) = super::super::will_complain::clause(rest, "a variable")? {
            custom_traits.push(crate::ast::routine_trait::will_entry(
                crate::ast::will_complain::COMPLAIN,
                block,
            ));
            rest = r;
            continue;
        }
        let (r, _) = ws1(after_will)?;
        let (r, phaser_name) = ident(r)?;
        let phaser_kind = match crate::ast::var_will::phase_kind(&phaser_name) {
            Some(kind) => kind,
            // One for a `trait_mod:<will>` of the program.
            None => {
                let Some((r2, phase, block)) = super::super::sub::will_trait(rest)? else {
                    return Err(PError::fatal_at("Missing block".to_string(), ws(r)?.0));
                };
                custom_traits.push(crate::ast::routine_trait::will_entry(&phase, block));
                rest = ws(r2)?.0;
                continue;
            }
        };
        let (r, _) = ws(r)?;
        let (r, body) = super::super::block(r)?;
        if will_phasers.is_empty() {
            let before = custom_traits.len() + usize::from(marks.dynamic_trait_pos.is_some());
            marks.will_traits_pos = u16::try_from(before).ok();
        }
        will_phasers.push((phaser_kind, body));
        let (r2, _) = ws(r)?;
        rest = r2;
    }

    // Postfix container typing (`my @a of Int`) and `is` traits, which may
    // alternate: `my Int $a of Str is default("z") of Rat` declares the type
    // three times over. Each redundant `of` is a *sorrow* in rakudo, and the
    // parse keeps going — which is why the double-`of` form is an
    // `X::Comp::Group` while the single one is a plain
    // `X::Syntax::Variable::ConflictingTypes` (roast S04-declarations/my-6e.t).
    // Collect them here and decide at the end rather than throwing on the first.
    let mut type_conflicts: Vec<(crate::ast::compile_error::CompileError, String)> = Vec::new();
    loop {
        let mut progressed = false;
        if let Some(after_of) = keyword("of", rest) {
            let (r, _) = ws1(after_of)?;
            let source = r;
            let (r, mut tc) =
                parse_type_constraint_expr(r).ok_or_else(|| PError::expected("type"))?;
            if let Some((mut decls, spelled)) = super::type_arg_decl::hoist(source, &tc)? {
                hoisted.append(&mut decls);
                tc = spelled;
            }
            let (r, _) = ws(r)?;
            super::refused_variable::refuse_native_hash(declared, Some(&tc))?;
            if let Some(outer) = type_constraint.as_deref() {
                let outer = match outer.strip_prefix("Callable[") {
                    Some(returned) if name.starts_with('&') => {
                        returned.strip_suffix(']').unwrap_or(outer)
                    }
                    _ => outer,
                };
                let mut attrs = crate::ast::compile_error::ErrAttrs::new();
                attrs.insert(
                    "outer",
                    crate::ast::compile_error::ErrAttr::package(crate::symbol::Symbol::intern(
                        outer,
                    )),
                );
                attrs.insert(
                    "inner",
                    crate::ast::compile_error::ErrAttr::package(crate::symbol::Symbol::intern(&tc)),
                );
                let msg = format!(
                    "{} not allowed here; variable list already declared with type {}",
                    tc, outer
                );
                attrs.insert(
                    "message",
                    crate::ast::compile_error::ErrAttr::str(msg.clone()),
                );
                type_conflicts.push((
                    crate::ast::compile_error::CompileError::make_instance(
                        crate::symbol::Symbol::intern("X::Syntax::Variable::ConflictingTypes"),
                        attrs,
                    ),
                    msg,
                ));
            }
            // `my @a of Int` with nothing before the `of`: RakuAST keeps it a
            // `Trait::Of`, not the declaration's `type`.
            if type_constraint.is_none() && custom_traits.is_empty() && !has_export_trait {
                marks.type_from_of = true;
            }
            // `my &f of Int` is `my Int &f`: the code returns `Int`.
            if name.starts_with('&') && !tc.starts_with("::") {
                tc = format!("Callable[{tc}]");
            }
            *type_constraint = Some(tc);
            rest = r;
            progressed = true;
        }
        while let Some(after_is) = keyword("is", rest) {
            crate::parser::stmt::decl::malformed_declarator::require_trait_name(after_is)?;
            let (r2, _) = ws1(after_is)?;
            let (r2, trait_name) = ident(r2)?;
            let r2 = strip_variable_trait_smiley(r2);
            // Captured before whitespace is skipped, same adjacency rule as
            // in the first `is`-trait loop above.
            let r2_immediate = r2;
            if trait_name == "default" && custom_traits.iter().any(|(t, _)| t == "default") {
                super::duplicate_trait::warn("default", declared);
            }
            let is_builtin = is_supported_variable_trait(&trait_name);
            let include_in_traits = !is_builtin || trait_name == "default";
            let (r2, _) = ws(r2)?;
            if let Some(r3) = r2.strip_prefix('(') {
                let (r3, _) = ws(r3)?;
                // The argument is a whole list: `is env(:sep<:>, :kvsep<=>)`.
                let argument = r3;
                let (r3, trait_arg) = crate::parser::stmt::assign::parse_comma_or_expr(r3)?;
                let trait_arg = match trait_name.as_str() {
                    "default" => super::default_trait::value_at_parse(
                        argument,
                        r3,
                        trait_arg,
                        crate::compile_time_loader::TraitTarget::Variable,
                    )?,
                    _ => trait_arg,
                };
                let (r3, _) = ws(r3)?;
                let (r3, _) = parse_char(r3, ')')?;
                let (r3, _) = ws(r3)?;
                if include_in_traits {
                    custom_traits.push((
                        crate::ast::escape_user_trait(&trait_name).into_owned(),
                        Some(trait_arg),
                    ));
                }
                rest = r3;
            } else if r2_immediate.starts_with('<') {
                let (r3, trait_arg) = crate::parser::primary::angle_list(r2_immediate)?;
                let (r3, _) = ws(r3)?;
                if include_in_traits {
                    custom_traits.push((
                        crate::ast::escape_user_trait(&trait_name).into_owned(),
                        Some(trait_arg),
                    ));
                }
                rest = r3;
            } else {
                if include_in_traits {
                    custom_traits.push((
                        crate::ast::escape_user_trait(&trait_name).into_owned(),
                        None,
                    ));
                }
                rest = r2;
            }
            progressed = true;
        }
        if !progressed {
            break;
        }
    }
    if let Some((first, first_msg)) = type_conflicts.first() {
        if type_conflicts.len() == 1 {
            return Err(PError::fatal_with_exception(
                format!("X::Syntax::Variable::ConflictingTypes: {}", first_msg),
                Box::new(first.clone()),
            ));
        }
        let rendered = type_conflicts
            .iter()
            .map(|(_, m)| m.as_str())
            .collect::<Vec<_>>()
            .join("\n");
        let sorrows = type_conflicts.iter().map(|(v, _)| v.clone()).collect();
        let group = crate::ast::compile_error::CompileError::make_comp_group(
            rendered,
            None,
            sorrows,
            Vec::new(),
        );
        return Err(PError::fatal_with_exception(
            format!("X::Comp::Group: {}", first_msg),
            Box::new(group),
        ));
    }
    if is_hash {
        *type_constraint = match (type_constraint.take(), hash_key_constraint.take()) {
            (Some(value_tc), Some(key_tc)) => {
                Some(crate::ast::keyed_hash::join(Some(&value_tc), &key_tc))
            }
            (None, Some(key_tc)) => {
                marks.implicit_value_type = true;
                Some(crate::ast::keyed_hash::join(None, &key_tc))
            }
            (value_tc, None) => value_tc,
        };
    }
    refuse_unparameterized_container(sigil, &custom_traits, type_constraint, &marks)?;
    if !marks.type_quant_hash(sigil, &mut custom_traits, type_constraint) {
        return Err(cannot_parameterize(
            "Too many positionals passed; expected 3 arguments but got 4",
        ));
    }

    // Optional `where` constraint on variable: my $x where * > 0
    let where_constraint = if let Some(r) = keyword("where", rest) {
        let (r, _) = ws(r)?;
        // An unparenthesized assignment introduces the declaration's
        // initializer, even if the predicate is itself a code variable.
        let (r, pred) = crate::parser::expr::expression_no_assign(r)?;
        crate::parser::stmt::sub_param::where_constraint::refuse_double_closure(&pred)?;
        let (r, _) = ws(r)?;
        rest = r;
        Some(Box::new(pred))
    } else {
        None
    };

    Ok((
        rest,
        MyDeclState {
            hoisted,
            apply_modifier,
            is_state,
            is_our,
            name: name.to_string(),
            anonymous: false,
            is_array,
            is_hash,
            type_constraint: type_constraint.clone(),
            shape_dims,
            has_dynamic_trait,
            has_export_trait,
            export_tags,
            custom_traits,
            marks,
            will_phasers,
            where_constraint,
        },
    ))
}

/// A package, enum, subset or routine declaration is a term too, so a
/// modifier on its line applies to it: `my class C { } for 1;` (#22962).
fn with_same_line_modifier(apply_modifier: bool, (rest, stmt): (&str, Stmt)) -> PResult<'_, Stmt> {
    if apply_modifier
        && crate::parser::stmt::modifier::leading_modifier_keyword(
            rest.trim_start_matches([' ', '\t']),
        )
        .is_some()
    {
        return crate::parser::stmt::modifier::parse_statement_modifier(rest, stmt);
    }
    Ok((rest, stmt))
}

/// The place behind what `input`, a declaration, writes ahead of `rest`.
// Cost: O(w), w = the white space ahead of `rest`.
fn site_ahead_of(input: &str, rest: &str) -> crate::ast::var_marks::DeclSite {
    let ahead = input
        .len()
        .checked_sub(rest.len())
        .and_then(|len| input.get(..len))
        .map_or(0, |ahead| ahead.trim_end().len());
    declared_site(input, &input[ahead..])
}

/// The place of the declared name written between `name` and `rest`, two
/// tails of the unit's source.
// Cost: O(1).
pub(in crate::parser::stmt) fn declared_site(
    name: &str,
    rest: &str,
) -> crate::ast::var_marks::DeclSite {
    crate::ast::var_marks::DeclSite {
        at: crate::parser::primary::source_span(name, rest).to,
        worries: !crate::parser::stmt::simple::worries_suppressed(),
    }
}

/// Refuse `my Int %h is Map` and `my Int @a is List`: `is` gives the type
/// written before the name to the container's class, and these two take none.
// Cost: O(t), t = the declaration's traits.
fn refuse_unparameterized_container(
    sigil: char,
    traits: &[(String, Option<Expr>)],
    type_constraint: &Option<String>,
    marks: &crate::ast::var_marks::VarMarks,
) -> Result<(), PError> {
    let typed = matches!(sigil, '@' | '%') && type_constraint.is_some() && !marks.type_from_trait;
    if typed
        && traits
            .iter()
            .any(|(name, _)| name == "Map" || name == "List")
    {
        return Err(cannot_parameterize(
            "Cannot find method 'parameterize' on object of type Perl6::Metamodel::ClassHOW",
        ));
    }
    Ok(())
}

/// The compile-time refusal of a container class that does not take the type
/// of its declaration, in rakudo's words.
// Cost: O(n), n = length of the message.
fn cannot_parameterize(message: &str) -> PError {
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.to_string()),
    );
    PError::fatal_with_exception(
        message.to_string(),
        Box::new(crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::AdHoc"),
            attrs,
        )),
    )
}
