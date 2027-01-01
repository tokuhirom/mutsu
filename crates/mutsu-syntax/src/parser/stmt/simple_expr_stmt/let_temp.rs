use crate::ast::temporize::{Assigned, Target, Temporized};
use crate::ast::{Expr, Stmt};
use crate::parser::expr::expression;
use crate::parser::helpers::{ws, ws1};
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::parser::stmt::idents::{ident, keyword};
use crate::parser::stmt::modifier::parse_statement_modifier;
use crate::parser::stmt::pub_shims::ident_pub;

mod method_lvalue;
use method_lvalue::{method_lvalue_temporize, quoted_method_temporize};

/// A `temp` / `let` the parser builds in its RakuAST shape: the prefix over its
/// lvalue and the assignment that follows (`ParsedStmt::Temporize`), lowered
/// to the save the compiler runs.
// Cost: O(n), n = size of the lvalue and the assigned expression.
fn temporize(is_temp: bool, target: Target, assigned: Assigned) -> Result<Stmt, PError> {
    crate::parser::stmt::control::parsed_block::finish(crate::ast::parsed::ParsedStmt::Temporize(
        Box::new(Temporized {
            is_temp,
            target,
            assigned,
        }),
    ))
    .map_err(PError::from_runtime)
}

/// A `let`/`temp` whose variable is followed by a COMPOUND assignment
/// (`let %h .= push: @v`, `temp $x //= 5`).
///
/// `let`/`temp` are statement prefixes over an assignment, and a compound one is
/// an assignment like any other — but only the plain `=` form had a branch, so
/// the bare `let %h` was taken alone and the `.= push` that followed became a
/// *topic* dot-assign: the push landed on `$_` and the container was left
/// untouched (`let %!r .= push: (a => 1); say %!r` answered `{}` where rakudo
/// answers `{a => 1}`). Parse the assignment as an ordinary expression from the
/// variable and run it after the save, the same lowering `temp $s[1]<k> = 23`
/// already uses.
///
/// `var_start` is the input positioned AT the variable; `rest` is what follows
/// its name. Returns `None` when no compound assignment follows.
fn let_compound_assign_stmt<'a>(
    var_start: &'a str,
    rest: &str,
    full_name: String,
    is_temp: bool,
) -> Option<PResult<'a, Stmt>> {
    if !compound_assignment_follows(rest) {
        return None;
    }
    Some((|| {
        let (r, assign_expr) = expression(var_start)?;
        parse_statement_modifier(
            r,
            temporize(
                is_temp,
                Target::Variable(full_name),
                Assigned::Compound(assign_expr),
            )?,
        )
    })())
}

/// Whether `rest` starts with `.=`, `+=`, `(|)=`, `mod=` or another compound
/// assignment operator.
// Cost: O(k), k = number of operators tried.
fn compound_assignment_follows(rest: &str) -> bool {
    use crate::parser::stmt::assign;
    rest.starts_with(".=")
        || assign::parse_compound_assign_op(rest).is_some()
        || assign::parse_set_compound_assign_op(rest).is_some()
        || assign::parse_custom_compound_assign_op(rest).is_some()
}

/// A `let`/`temp` of one subscripted element, `@a[i]`, `%h<k>` or `%h{EXPR}`,
/// with an optional `= value` or compound assignment. `var_start` is the input
/// at the variable, `rest` is positioned right after its name. Returns `None` when no subscript follows. The `{EXPR}` spelling was
/// missing, so `temp %!replacing{$key} = True` (Pod::To::PDF::Lite) failed to
/// parse while `temp %h<key>` worked.
fn let_subscript_stmt<'a>(
    var_start: &'a str,
    rest: &'a str,
    full_name: &str,
    is_temp: bool,
) -> Option<PResult<'a, Stmt>> {
    let spelling = if rest.starts_with('<') {
        crate::ast::IndexSpelling::Angle
    } else {
        crate::ast::IndexSpelling::Subscript
    };
    let is_positional = rest.starts_with('[');
    let (after_index, index) = if let Some(key_rest) = rest.strip_prefix('<')
        && let Some(end_pos) = key_rest.find('>')
    {
        // A word list (`temp %h<a b>`) is a slice.
        let mut words = key_rest[..end_pos]
            .split_whitespace()
            .map(|word| Expr::Literal(crate::ast::Literal::str(word.to_string())));
        let key = match (words.next(), words.next()) {
            (Some(key), None) => key,
            (first, second) => {
                Expr::ArrayLiteral(first.into_iter().chain(second).chain(words).collect())
            }
        };
        (Ok(&key_rest[end_pos + 1..]), key)
    } else {
        let close = match rest.as_bytes().first() {
            Some(b'[') => ']',
            Some(b'{') => '}',
            _ => return None,
        };
        let parsed = (|| {
            let (r, _) = ws(&rest[1..])?;
            let (r, idx) = crate::parser::stmt::parse_comma_or_expr(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, close)?;
            Ok((r, idx))
        })();
        match parsed {
            Ok((r, idx)) => (Ok(r), idx),
            Err(e) => return Some(Err(e)),
        }
    };
    Some((|| {
        let (r, _) = ws(after_index?)?;
        // A compound assignment to the element (`temp %h<k> //= v`,
        // Net::HTTP): save the element, then run the whole assignment as an
        // ordinary expression, the lowering `let_compound_assign_stmt` uses
        // for a plain variable.
        if compound_assignment_follows(r) {
            let (r, assign_expr) = expression(var_start)?;
            let element =
                crate::ast::temporize::element_expr(full_name, &index, is_positional, spelling);
            return parse_statement_modifier(
                r,
                temporize(
                    is_temp,
                    Target::Element(element),
                    Assigned::Compound(assign_expr),
                )?,
            );
        }
        let (r, value) = if r.starts_with('=') && !r.starts_with("==") {
            let (r, _) = ws(&r[1..])?;
            // An element takes the whole list: `temp @a[0] = 3, 4`.
            let (r, value) = crate::parser::stmt::parse_comma_or_expr(r)?;
            (r, Assigned::Plain(value))
        } else {
            (r, Assigned::No)
        };
        let element =
            crate::ast::temporize::element_expr(full_name, &index, is_positional, spelling);
        parse_statement_modifier(r, temporize(is_temp, Target::Element(element), value)?)
    })())
}

/// The value of `let @a = 1, 2` / `temp %h = a => 1, b => 2`: a container is
/// list-assigned, so the right side is the whole comma list, not its first
/// item (which left `temp @a = 3, 4` assigning `3` and running `4` as a
/// statement of its own).
fn assigned_value(sigil: char, input: &str) -> PResult<'_, Expr> {
    if sigil == '$' {
        expression(input)
    } else {
        crate::parser::stmt::parse_comma_or_expr(input)
    }
}

/// The value of an assignment that was read as one expression, with the rest of
/// the list that an element takes: `temp $s[1]<k> = 3, 4`.
// Cost: O(n), n = length of the list.
fn listed_value(first: Expr, rest: &str) -> PResult<'_, Expr> {
    let (after, _) = ws(rest)?;
    let Some(more) = after.strip_prefix(',') else {
        return Ok((rest, first));
    };
    let (more, _) = ws(more)?;
    if more.is_empty() || more.starts_with([';', '}', ')']) {
        return Ok((more, Expr::ArrayLiteral(vec![first])));
    }
    let (rest, others) = crate::parser::stmt::parse_comma_or_expr(more)?;
    let mut items = vec![first];
    match others {
        Expr::ArrayLiteral(others) => items.extend(others),
        other => items.push(other),
    }
    Ok((rest, Expr::ArrayLiteral(items)))
}

/// `temp f() = 5`, `temp OUTER::<$x>`, `temp 5`: a prefix over an operand that
/// is not spelled as a variable. The prefix binds as tightly as a symbolic
/// unary one, so its operand is a power-level term. What else the statement
/// goes on with (`+ 1`) is parsed but never runs.
// Cost: O(n), n = length of the statement.
fn operand_stmt(input: &str, is_temp: bool) -> PResult<'_, Stmt> {
    let (after, operand) = crate::parser::expr::precedence::power_operand(input)?;
    let (after, _) = ws(after)?;
    let target = crate::ast::temporize::operand_target(operand);
    if compound_assignment_follows(after) {
        let (rest, assignment) = expression(input)?;
        return parse_statement_modifier(
            rest,
            temporize(is_temp, target, Assigned::Compound(assignment))?,
        );
    }
    if let Some(value) = after.strip_prefix('=')
        && !value.starts_with(['=', '>', ':'])
    {
        let (value, _) = ws(value)?;
        let (rest, value) = assigned_value(target_sigil(&target), value)?;
        return parse_statement_modifier(rest, temporize(is_temp, target, Assigned::Plain(value))?);
    }
    let (rest, _) = expression(input)?;
    refuse_binding(rest, input)?;
    parse_statement_modifier(rest, temporize(is_temp, target, Assigned::No)?)
}

/// `let $s[1]<k> = v`, `temp $h.<k> = v`, `temp %.h<k> = v`: an element that
/// [`let_subscript_stmt`] cannot spell, as it is no subscript written right
/// after a variable, or not the only one. `None` for anything else.
// Cost: O(n), n = length of the statement.
fn general_element_stmt(input: &str, is_temp: bool) -> Option<PResult<'_, Stmt>> {
    let (after, operand) = crate::parser::expr::precedence::power_operand(input).ok()?;
    let target = match &operand {
        Expr::Index { target, .. } => target,
        // `temp $code(1) = v`: the container that the call answers.
        Expr::MultiDimIndex { .. } | Expr::CallOn { .. } => {
            return Some(operand_stmt(input, is_temp));
        }
        _ => return None,
    };
    let written = &input[..input.len() - after.len()];
    let dotted = written
        .trim_start_matches(['$', '@', '%', '!', '*'])
        .split(['<', '[', '{', '«'])
        .next()
        .is_some_and(|name| name.contains('.'));
    (dotted || is_compound_elem_container(target)).then(|| operand_stmt(input, is_temp))
}

/// `temp @a.head = v`, `let %h.AT-KEY("k")`, `temp $a.first(2) = v`: a method
/// that answers an element of a variable. `None` for anything else.
// Cost: O(n), n = length of the statement.
fn element_method_stmt(input: &str, is_temp: bool) -> Option<PResult<'_, Stmt>> {
    let (_, operand) = crate::parser::expr::precedence::power_operand(input).ok()?;
    let on_aggregate = matches!(
        &operand,
        Expr::MethodCall { target, .. }
            if matches!(target.as_ref(), Expr::ArrayVar(name) | Expr::HashVar(name)
                if !name.is_empty())
    );
    // `$o.list = 1, 2` is an accessor's: no method that lists elements.
    let lists = matches!(
        operand.peel_parens(),
        Expr::MethodCall { name, .. }
            if name.with_str(|name| {
                matches!(name, "list" | "values" | "sort" | "reverse" | "grep" | "skip")
            })
    );
    (on_aggregate || !lists && crate::ast::temporize::answers_element(&operand))
        .then(|| operand_stmt(input, is_temp))
}

/// `temp @$r`, `temp %($r) = v`: an aggregate that a contextualizer reaches.
/// `None` for anything else, an element of one (`temp @($r)[0]`) included.
// Cost: O(n), n = length of the statement.
fn contextualized_stmt(input: &str, is_temp: bool) -> Option<PResult<'_, Stmt>> {
    let after_sigil = input.strip_prefix(['@', '%'])?;
    if !after_sigil.starts_with(['$', '(']) {
        return None;
    }
    let (_, operand) = crate::parser::expr::precedence::power_operand(input).ok()?;
    crate::ast::call_result::contextualized_sigil(&operand)
        .is_some()
        .then(|| operand_stmt(input, is_temp))
}

/// `temp $x := 5`: what the prefix answers is no name to bind.
// Cost: O(1).
fn refuse_binding(rest: &str, statement: &str) -> Result<(), PError> {
    match rest.starts_with(":=") || rest.starts_with("::=") {
        true => Err(PError::no_bind_target(statement)),
        false => Ok(()),
    }
}

/// The sigil that says how `target` is assigned: a list to `@` and `%`.
// Cost: O(1).
fn target_sigil(target: &Target) -> char {
    let key = match target {
        Target::Variable(key) => Some(key.as_str()),
        // An element takes the whole list: `temp $h.<a> = 3, 4`.
        Target::Element(Expr::Index { .. } | Expr::MultiDimIndex { .. })
        | Target::Operand(Expr::MultiDimIndex { .. }) => Some("@"),
        Target::Operand(Expr::Index { target, index, .. })
            if matches!(target.as_ref(), Expr::PseudoStash(_)) =>
        {
            match index.as_ref() {
                Expr::Literal(key) => key.as_str(),
                _ => None,
            }
        }
        Target::Operand(operand) => match operand.peel_parens() {
            Expr::SymbolicDeref { sigil, .. } => Some(sigil.as_str()),
            // `temp ($a, $b) = 5, 6` is a list assignment, though refused, and
            // so is one to a sigilless name, which may be an aggregate's.
            Expr::ArrayLiteral(_) | Expr::BareWord(_) => Some("@"),
            // `temp @($r) = 5, 6` assigns a list; `temp @$r = 5, 6` assigns 5.
            operand @ Expr::Contextualizer { .. } => {
                crate::ast::call_result::contextualized_sigil(operand)
            }
            _ => None,
        },
        _ => None,
    };
    key.and_then(|key| key.chars().next())
        .filter(|c| matches!(c, '@' | '%'))
        .unwrap_or('$')
}

/// The name of a temporized variable after its sigil and twigil, with its
/// package: `temp $Foo::Bar::scalar`.
// Cost: O(n), n = length of the name.
fn temporized_name(input: &str) -> PResult<'_, String> {
    let (mut rest, mut name) = ident(input)?;
    while let Some(after_sep) = rest.strip_prefix("::")
        && let Ok((after_segment, segment)) = ident_pub(after_sep)
    {
        name = format!("{name}::{segment}");
        rest = after_segment;
    }
    Ok((rest, name))
}

/// Parse `let` statement: `let $var = expr`, `let $var`, `let @arr[idx] = expr`.
pub fn let_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("let", input).ok_or_else(|| PError::expected("let statement"))?;
    let (rest, _) = ws1(rest)?;
    // `let $obj.m = v`, `let Type.m = v`, a bare `let $obj.m;` (#18392).
    if let Some(parsed) = contextualized_stmt(rest, false) {
        return parsed;
    }
    if let Some(parsed) = element_method_stmt(rest, false) {
        return parsed;
    }
    if let Ok((expr_rest, written)) = expression(rest) {
        if let Some(parsed) = quoted_method_temporize(&written, expr_rest, false) {
            return parsed;
        }
        let expr = crate::parser::lowered_assignment(written.clone());
        if let Some(parsed) = method_lvalue_temporize(&written, &expr, expr_rest, false) {
            return parsed;
        }
    }
    // Parse sigil + var name
    let sigil = rest
        .chars()
        .next()
        .ok_or_else(|| PError::expected("variable after let"))?;
    if sigil != '$' && sigil != '@' && sigil != '%'
        || rest[1..].starts_with("::")
        || rest.starts_with("$(")
    {
        return operand_stmt(rest, false);
    }
    if let Some(parsed) = general_element_stmt(rest, false) {
        return parsed;
    }
    let var_start = rest;
    let rest_after_sigil = &rest[1..];
    // An ATTRIBUTE is as temporizable as a lexical: `let %!record`, `temp $!x`.
    // Only the plain spelling was recognized here, so `let $!x = 2` fell out of
    // this parser entirely and came back as the bareword `let` followed by an
    // ordinary assignment — the save was silently dropped — while the term-position
    // form `(let %!record)` (Data::Record::Map, #7954) was a hard parse error.
    // The attribute's env key carries the twigil (`%!r`, `!x`), exactly as
    // `HashVar("!r")` / `Var("!x")` spell it everywhere else.
    // A dynamic `let $*CWD = ...` likewise, as `temp` already allowed.
    let (rest_after_sigil, twigil) = match rest_after_sigil.chars().next() {
        Some(t @ ('!' | '*' | '?')) => (&rest_after_sigil[1..], &rest_after_sigil[..t.len_utf8()]),
        _ => (rest_after_sigil, ""),
    };
    let (rest, var_name) = temporized_name(rest_after_sigil)?;
    // Env key: scalars strip $, arrays/hashes keep sigil; both keep the twigil.
    let full_name = if sigil == '$' {
        format!("{}{}", twigil, var_name)
    } else {
        format!("{}{}{}", sigil, twigil, var_name)
    };
    let (rest, _) = ws(rest)?;

    if let Some(parsed) = let_subscript_stmt(var_start, rest, &full_name, false) {
        return parsed;
    }

    if let Some(parsed) = let_compound_assign_stmt(var_start, rest, full_name.clone(), false) {
        return parsed;
    }

    // Check for assignment: let $var = expr
    if rest.starts_with('=') && !rest.starts_with("==") {
        let val_rest = &rest[1..];
        let (val_rest, _) = ws(val_rest)?;
        let (val_rest, val_expr) = assigned_value(sigil, val_rest)?;
        return parse_statement_modifier(
            val_rest,
            temporize(
                false,
                Target::Variable(full_name),
                Assigned::Plain(val_expr),
            )?,
        );
    }

    refuse_binding(rest, input)?;
    // Bare let: let $var / let @arr / let %hash
    parse_statement_modifier(
        rest,
        temporize(false, Target::Variable(full_name), Assigned::No)?,
    )
}

/// Whether an element lvalue's container is anything other than a plain
/// variable — a further subscript (`$s[1]<k>`) or a parenthesized operand
/// (`(@a)[0]`). Those are the shapes the single-level `let_subscript_stmt`
/// path below cannot spell, so they go through the nested-lvalue lowering.
// Cost: O(1).
fn is_compound_elem_container(target: &Expr) -> bool {
    matches!(
        target,
        Expr::Index { .. }
            | Expr::Grouped(_)
            | Expr::MethodCall { .. }
            | Expr::CallOn { .. }
            | Expr::Contextualizer { .. }
    )
}

/// Parse a variable from `undefine(...)` or `undefine $var` inside a `temp` context.
fn parse_temp_undefine_var(input: &str) -> Result<(&str, String), PError> {
    if let Some(inner) = input.strip_prefix('(') {
        let (inner, _) = ws(inner)?;
        let s = inner.chars().next().unwrap_or(' ');
        if s == '$' || s == '@' || s == '%' {
            let after_s = &inner[1..];
            let (after_id, id) = ident(after_s)?;
            let (after_id, _) = ws(after_id)?;
            let after_id = after_id
                .strip_prefix(')')
                .ok_or_else(|| PError::expected("closing paren"))?;
            let full = if s == '$' { id } else { format!("{}{}", s, id) };
            Ok((after_id, full))
        } else {
            Err(PError::expected("variable after undefine("))
        }
    } else {
        let s = input.chars().next().unwrap_or(' ');
        if s == '$' || s == '@' || s == '%' {
            let after_s = &input[1..];
            let (after_id, id) = ident(after_s)?;
            let full = if s == '$' { id } else { format!("{}{}", s, id) };
            Ok((after_id, full))
        } else {
            Err(PError::expected("variable after undefine"))
        }
    }
}

/// `temp my $x = 1` / `temp our $out = ''`: `temp` over a declaration.
///
/// The declarator's initializer belongs to the declaration, so the declaration
/// runs first and `temp` then saves the value it left (rakudo restores `''`,
/// not the package variable's earlier value, at scope exit). Lowered to the
/// declaration followed by a bare `temp` of the declared variable. Without this
/// `temp` was left behind as a bare word statement of its own (#10257).
///
/// Returns `None` when no single-variable declaration follows.
fn temp_declaration_stmt(input: &str) -> Option<PResult<'_, Stmt>> {
    if !["my", "our", "state"]
        .iter()
        .any(|kw| keyword(kw, input).is_some())
    {
        return None;
    }
    let (rest, decl) = crate::parser::stmt::decl::my_decl_expr(input).ok()?;
    let Stmt::VarDecl { .. } = &decl else {
        return None;
    };
    let stmt = crate::parser::stmt::control::parsed_block::finish_total(
        crate::ast::parsed::ParsedStmt::TempDecl(Box::new(decl)),
    );
    Some(parse_statement_modifier(rest, stmt))
}

/// Parse `temp` statement — same semantics as `let` (save/restore at scope exit).
pub fn temp_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("temp", input).ok_or_else(|| PError::expected("temp statement"))?;
    let (rest, _) = ws1(rest)?;
    if let Some(parsed) = temp_declaration_stmt(rest) {
        return parsed;
    }
    if let Some(parsed) = contextualized_stmt(rest, true) {
        return parsed;
    }
    if let Some(parsed) = element_method_stmt(rest, true) {
        return parsed;
    }
    if let Ok((expr_rest, written)) = expression(rest) {
        if let Some(parsed) = quoted_method_temporize(&written, expr_rest, true) {
            return parsed;
        }
        // The forms below read the assignment's executable shape.
        let expr = crate::parser::lowered_assignment(written.clone());
        // temp on a *multi-level* indexed lvalue: `temp $s[1]<k>[1] = 23`.
        // `expression` parses the whole `lvalue = value` into a nested
        // `IndexAssign` (its `target` is itself an `Index`). The single-level
        // `temp @a[i] = v` / `temp %h<k> = v` forms below cannot represent this
        // chain, so the `Let` carries the whole assignment as its value and the
        // compiler temporizes the element that assignment's target names.
        if let Expr::IndexAssign {
            target,
            index,
            value,
            is_positional,
            ..
        } = &expr
            && is_compound_elem_container(target)
            && (crate::ast::temporize::base_name(target).is_some()
                || matches!(target.as_ref(), Expr::MethodCall { .. }))
        {
            let element = Expr::Index {
                target: target.clone(),
                index: index.clone(),
                is_positional: *is_positional,
                spelling: Default::default(),
            };
            let (expr_rest, value) = listed_value((**value).clone(), expr_rest)?;
            return parse_statement_modifier(
                expr_rest,
                temporize(true, Target::Element(element), Assigned::Plain(value))?,
            );
        }
        // A bare element temp with no assignment over the same compound
        // shapes: `temp (@a)[0];`, `temp $s[1]<k>;`. The `Let` carries the
        // element expression itself and the compiler saves that element.
        if let Expr::Index { target, .. } = &expr
            && is_compound_elem_container(target)
            && (crate::ast::temporize::base_name(target).is_some()
                || matches!(target.as_ref(), Expr::MethodCall { .. }))
        {
            return parse_statement_modifier(
                expr_rest,
                temporize(true, Target::Element(expr), Assigned::No)?,
            );
        }
        if let Some(parsed) = method_lvalue_temporize(&written, &expr, expr_rest, true) {
            return parsed;
        }
    }
    // temp undefine($var) [= value]:
    // With assignment: temp saves $d, undefine, assign "baz"; restore at scope exit.
    // Without assignment: just undefine (temp on return value is a no-op).
    if let Some(after_undef) = rest.strip_prefix("undefine")
        && (after_undef.starts_with('(') || after_undef.starts_with(' '))
    {
        let (after_undef, _) = ws(after_undef)?;
        let (var_rest, var_name) = parse_temp_undefine_var(after_undef)?;
        let (var_rest, _) = ws(var_rest)?;
        let make_var_expr = |vn: &str| -> Expr {
            if let Some(stripped) = vn.strip_prefix('@') {
                Expr::ArrayVar(stripped.to_string())
            } else if let Some(stripped) = vn.strip_prefix('%') {
                Expr::HashVar(stripped.to_string())
            } else {
                Expr::Var(vn.to_string())
            }
        };
        // With assignment: temp undefine($d) = "baz"
        // Semantics: undefine $d first, then temp saves the undefined state,
        // then assign "baz". On scope exit, temp restores to undefined.
        if var_rest.starts_with('=') && !var_rest.starts_with("==") {
            let rhs_rest = &var_rest[1..];
            let (rhs_rest, _) = ws(rhs_rest)?;
            let (rhs_rest, rhs_expr) = expression(rhs_rest)?;
            return parse_statement_modifier(
                rhs_rest,
                temporize(true, Target::Undefine(var_name), Assigned::Plain(rhs_expr))?,
            );
        }
        // Bare: temp undefine($c) — just undefine (no temp wrapping)
        return parse_statement_modifier(
            var_rest,
            Stmt::Expr(Expr::Call {
                name: crate::symbol::Symbol::intern("undefine"),
                args: vec![make_var_expr(&var_name)],
                listop: false,
            }),
        );
    }
    // Parse sigil + optional twigil + var name
    let sigil = rest
        .chars()
        .next()
        .ok_or_else(|| PError::expected("variable after temp"))?;
    if sigil != '$' && sigil != '@' && sigil != '%'
        || rest[1..].starts_with("::")
        || rest.starts_with("$(")
    {
        return operand_stmt(rest, true);
    }
    if let Some(parsed) = general_element_stmt(rest, true) {
        return parsed;
    }
    let var_start = rest;
    let after_sigil = &rest[1..];
    // Handle special variables: $/, $!
    //
    // `$!` names the error variable only when nothing follows it: `$!x` is the
    // ATTRIBUTE `x`, and reading its `!` as the special variable made
    // `temp $!x = 2` a `temp $!` followed by an assignment to a stray lexical
    // `x`, so the attribute was never written at all (`say $!x` answered 1 where
    // rakudo answers 2). The twigil branch below is what handles it.
    if sigil == '$'
        && (after_sigil.starts_with('/')
            || (after_sigil.starts_with('!')
                && !after_sigil[1..].starts_with(crate::parser::helpers::is_raku_identifier_start)))
    {
        let special_char = &after_sigil[..1];
        let rest_after = &after_sigil[1..];
        let full_name = special_char.to_string();
        let (rest_after, _) = ws(rest_after)?;
        // Check for assignment: temp $/ = expr
        if rest_after.starts_with('=') && !rest_after.starts_with("==") {
            let val_rest = &rest_after[1..];
            let (val_rest, _) = ws(val_rest)?;
            let (val_rest, val_expr) = expression(val_rest)?;
            return parse_statement_modifier(
                val_rest,
                temporize(true, Target::Variable(full_name), Assigned::Plain(val_expr))?,
            );
        }
        // Bare temp: temp $/
        return parse_statement_modifier(
            rest_after,
            temporize(true, Target::Variable(full_name), Assigned::No)?,
        );
    }
    // Handle twigils: $*CWD, $?FILE, etc.
    let (after_twigil, twigil) = if after_sigil.starts_with('*')
        || after_sigil.starts_with('?')
        || after_sigil.starts_with('!')
    {
        (&after_sigil[1..], &after_sigil[..1])
    } else {
        (after_sigil, "")
    };
    let (rest, var_name) = temporized_name(after_twigil)?;
    // Build full env key including twigil
    let full_name = if sigil == '$' {
        if twigil.is_empty() {
            var_name
        } else {
            format!("{}{}", twigil, var_name)
        }
    } else {
        format!("{}{}{}", sigil, twigil, var_name)
    };
    let (rest, _) = ws(rest)?;

    if let Some(parsed) = let_subscript_stmt(var_start, rest, &full_name, true) {
        return parsed;
    }

    if let Some(parsed) = let_compound_assign_stmt(var_start, rest, full_name.clone(), true) {
        return parsed;
    }

    // Check for assignment: temp $*CWD = expr
    if rest.starts_with('=') && !rest.starts_with("==") {
        let val_rest = &rest[1..];
        let (val_rest, _) = ws(val_rest)?;
        let (val_rest, val_expr) = assigned_value(sigil, val_rest)?;
        return parse_statement_modifier(
            val_rest,
            temporize(true, Target::Variable(full_name), Assigned::Plain(val_expr))?,
        );
    }
    refuse_binding(rest, input)?;
    // Bare temp: temp $var
    parse_statement_modifier(
        rest,
        temporize(true, Target::Variable(full_name), Assigned::No)?,
    )
}
