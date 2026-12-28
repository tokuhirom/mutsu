mod attr_paren_suffix;
mod call_assign_target;
pub use call_assign_target::call_assign_invocant;
mod constant_subset;
pub(in crate::parser::stmt) mod default_trait;
mod definite_init;
pub mod destructure;
mod duplicate_trait;
mod enum_decl;
pub use enum_decl::{enum_value_names, enum_value_names_are_complete, enum_variants_from_body};
mod enum_decl_traits;
mod handles;
pub(in crate::parser::stmt) mod has_decl;
pub(in crate::parser) mod has_tail;
mod has_trait_argument;
pub use has_decl::{attribute_type_seed, refuse_anon_variable};
mod helpers;
pub use helpers::{is_supported_variable_trait, normalize_language_version};
pub(super) mod malformed_declarator;
mod my_decl;
mod my_decl_assign;
mod my_decl_dispatch;
mod my_decl_helpers;
mod pragma_args;
mod refused_variable;
mod shape_suffix;
pub(in crate::parser) use refused_variable::{refusal, refuse_native_hash};
mod signature_literal;
mod type_arg_decl;
mod unreadable;
mod use_decl;
mod use_experimental;

// Re-export public items that were previously accessible from the flat `decl` module.
pub use constant_subset::{ANON_SUBSET_PREFIX, mint_anon_subset_name};
pub(in crate::parser) use constant_subset::{anon_subset_term, inline_subset_term};
pub(in crate::parser::stmt) use constant_subset::{constant_decl, constant_stmt, subset_decl};
pub(in crate::parser) use duplicate_trait::{
    warn as warn_duplicate_trait, warn_repeated as warn_repeated_traits, warn_repeated_routine,
};
pub use enum_decl::{anon_enum_decl, enum_decl};
pub use handles::handle_specs_from_term;
pub(in crate::parser) use handles::handles_clause_term;
pub(in crate::parser::stmt) use handles::parse_handle_specs;
pub(in crate::parser::stmt) use has_decl::has_decl;
pub(in crate::parser::stmt) use helpers::parse_array_shape_suffix;
pub(in crate::parser::stmt) use helpers::register_term_symbol_from_decl_name;
pub(in crate::parser::stmt) use my_decl::{
    declared_site, infix_follows_declarator, is_bare_declaration, my_decl, my_decl_expr,
};
pub(in crate::parser::stmt) use my_decl_dispatch::our_routine;
pub use use_decl::leading_version_pragma_end;
pub(in crate::parser::stmt) use use_decl::{import_stmt, need_stmt, no_stmt, use_stmt};

use super::super::expr::expression_no_feed;
use super::super::helpers::{ws, ws1};
use super::super::parse_result::{PError, PResult, parse_char, take_while1};

use crate::ast::{Expr, PhaserKind, Stmt};
use crate::token_kind::TokenKind;

use super::sub::parse_type_constraint_expr;
use super::{
    class::{module_decl, package_decl_my, proto_decl_scoped, role_decl},
    keyword, parse_assign_expr_or_comma, parse_statement_modifier,
};

use super::super::parse_result::take_while_opt;
use super::{
    class_decl_body, method_decl_body, method_decl_body_my, parse_comma_or_expr, sub_decl_body,
};

/// The refusal of a declaration with two types: `my Int Str $x`.
const MULTIPLE_CONSTRAINTS: &str =
    "FATAL:X::Comp::NYI: Multiple prefix constraints not yet implemented. Sorry.";

fn parse_decl_type_constraint(input: &str) -> Option<(&str, String)> {
    let (mut rest, mut type_name) = parse_type_constraint_expr(input)?;
    loop {
        let (after_ws, _) = ws(rest).ok()?;
        let Some(after_of) = keyword("of", after_ws) else {
            break;
        };
        let (after_of, _) = ws1(after_of).ok()?;
        let (after_inner, inner_type) = parse_decl_type_constraint(after_of)?;
        type_name = format!("{}[{}]", type_name, inner_type);
        rest = after_inner;
    }
    Some((rest, type_name))
}

/// The statement for a declaration with `will` traits: kept as a
/// [`crate::ast::parsed::ParsedStmt::WillDecl`] (lowered where it is built, or
/// kept for a `.AST` parse). `Err` carries the message of a `will begin`
/// that died at parse time.
// Cost: O(n), n = size of the declaration and the phaser bodies.
pub fn will_decl(
    stmt: Stmt,
    var_name: &str,
    will_phasers: Vec<(PhaserKind, Vec<Stmt>)>,
) -> Result<Stmt, String> {
    if will_phasers.is_empty() {
        return Ok(stmt);
    }
    // A `will begin` of the program's top level runs now, as on rakudo,
    // when the loader takes it (ADR-20414); one that dies fails the
    // compile with this message.
    let will_phasers = super::simple::run_unit_will_begins(&stmt, var_name, will_phasers)?;
    Ok(super::control::parsed_block::finish_total(
        crate::ast::parsed::ParsedStmt::WillDecl {
            decl: Box::new(stmt),
            name: var_name.to_string(),
            phasers: will_phasers,
        },
    ))
}

pub(super) fn strip_type_smiley_suffix(type_name: &str) -> &str {
    crate::type_smiley::strip_type_smiley(type_name)
}

pub fn typed_default_expr(type_name: &str) -> Expr {
    let base = strip_type_smiley_suffix(type_name);
    // A user type (`my subset int8 of Int ...`) shadows the native spelling,
    // so `my int8 $c` is its type object (Nil here), not the native 0/""/0e0.
    let shadowed = super::simple::is_user_declared_type(base);
    if base == "Mu" {
        Expr::BareWord("Mu".to_string())
    } else if shadowed {
        Expr::Literal(crate::ast::Literal::NIL)
    } else if crate::native_types::is_native_int_type(base) {
        // Includes the C-width aliases (`ulong`, `size_t`, …): an
        // uninitialized `my size_t $sz;` reads as 0, not Nil (DBDish::Pg's
        // `escapeBytea` declares its out-length slot exactly this way).
        Expr::Literal(crate::ast::Literal::int(0))
    } else if base == "num" || base == "num32" || base == "num64" {
        Expr::Literal(crate::ast::Literal::num(0.0))
    } else if base == "str" {
        Expr::Literal(crate::ast::Literal::str("".to_string()))
    } else {
        Expr::Literal(crate::ast::Literal::NIL)
    }
}

/// The declared type `constraint` whose type object an unassigned scalar
/// starts as. `None` for a `Mu` variable with an `is default(...)` among
/// `traits`: the trait gives it its first value.
// Cost: O(t), t = number of traits.
pub fn seed_type<'a>(
    constraint: Option<&'a str>,
    traits: &[(String, Option<Expr>)],
) -> Option<&'a str> {
    constraint.filter(|constraint| {
        strip_type_smiley_suffix(constraint) != "Mu"
            || !traits.iter().any(|(name, _)| name == "default")
    })
}

pub fn default_decl_expr(
    is_array: bool,
    is_hash: bool,
    shape_dims: Option<&[Expr]>,
    type_constraint: Option<&str>,
) -> Expr {
    if is_array {
        if let Some(dims) = shape_dims {
            helpers::shaped_array_new_expr(dims.to_vec())
        } else {
            Expr::Literal(crate::ast::Literal::empty_array())
        }
    } else if is_hash {
        Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer)
    } else if let Some(tc) = type_constraint {
        typed_default_expr(tc)
    } else {
        Expr::Literal(crate::ast::Literal::NIL)
    }
}

/// Take the declarations that follow `first` after commas in one statement
/// (`my $a = 1, my $b = 2, my $c = 3;`). A declaration inside an expression
/// (`statement` false) is one term: the commas after it belong to the
/// enclosing argument list or list (`f(my $p = 1, my $q = 2)`).
// Cost: O(n), n = the text of the declarations taken.
fn parse_comma_chained_decls<'a>(
    input: &'a str,
    first: Stmt,
    statement: bool,
) -> PResult<'a, Stmt> {
    use crate::ast::parsed::ParsedStmt;
    if !statement {
        return Ok((input, first));
    }
    let mut rest = input;
    let mut chained = Vec::new();
    loop {
        let (r, _) = ws(rest)?;
        let Some(after_comma) = r.strip_prefix(',') else {
            break;
        };
        let (after_ws, _) = ws(after_comma)?;
        // Only another declaration continues the chain.
        if keyword("my", after_ws).is_none()
            && keyword("our", after_ws).is_none()
            && keyword("state", after_ws).is_none()
        {
            break;
        }
        let (r, next) = my_decl::my_decl_inner(after_ws, false)?;
        // `my $a = 1, my $b = 2 and f()`: the word-logical ends the statement.
        let (r, next) = match crate::ast::decl_tail::head_name(&next) {
            Some(name) => {
                let seed = crate::parser::stmt::word_logical_split::seed_read_expr(name);
                crate::parser::stmt::word_logical_split::wrap_trailing_word_logical(r, next, seed)?
            }
            None => (r, next),
        };
        chained.push(next);
        rest = r;
    }
    if chained.is_empty() {
        return Ok((input, first));
    }
    let mut declarations = ParsedStmt::comma_operands(first);
    for next in chained {
        declarations.extend(ParsedStmt::comma_operands(next));
    }
    Ok((
        rest,
        crate::parser::stmt::control::parsed_block::finish_total(ParsedStmt::CommaDecls(
            declarations,
        )),
    ))
}

/// Detect "two terms in a row" right after a sink expression parsed inside a
/// scalar declaration's trailing comma list (`my $x = 1, 2 3;`): a pure-value
/// sink item immediately followed on the same line by another unambiguous
/// term, with neither a comma nor a statement end/modifier between them.
/// Mirrors the initializer-level check in `my_decl_assign.rs`; the legitimate
/// continuations here are a further comma item, the statement end, or a
/// trailing statement modifier (`my $x = 1, 2 if True;` is valid Raku).
fn check_sink_expr_two_terms_boundary<'a>(sink_expr: &Expr, rest: &'a str) -> PResult<'a, ()> {
    let (rest_trimmed, _) = ws(rest)?;
    let gap = &rest[..rest.len() - rest_trimmed.len()];
    let separated_by_newline = gap.contains('\n') || gap.contains('\r');
    if !separated_by_newline
        && crate::parser::term_boundary::is_pure_value_expr(sink_expr)
        && !rest_trimmed.is_empty()
        && !rest_trimmed.starts_with(';')
        && !rest_trimmed.starts_with('}')
        && !rest_trimmed.starts_with(',')
        && !super::modifier::is_stmt_modifier_keyword(rest_trimmed)
        && crate::parser::term_boundary::starts_with_unambiguous_term(rest_trimmed)
    {
        return Err(PError::fatal_at(
            "Confused. Two terms in a row".to_string(),
            rest_trimmed,
        ));
    }
    Ok((rest, ()))
}

/// Consume trailing comma-separated sink expressions after a scalar declaration.
/// In Raku, `my $c = 1, 2, 3;` is valid: `$c` gets `1`, and `2, 3` are in sink context.
fn consume_scalar_decl_trailing_comma<'a>(input: &'a str, first: Stmt) -> PResult<'a, Stmt> {
    let (r, _) = ws(input)?;
    if !r.starts_with(',') || r.starts_with(",,") {
        return Ok((input, first));
    }
    // Don't consume if followed by another declaration — that's handled by parse_comma_chained_decls
    let after_comma = &r[1..];
    let (after_ws, _) = ws(after_comma)?;
    if keyword("my", after_ws).is_some()
        || keyword("our", after_ws).is_some()
        || keyword("state", after_ws).is_some()
    {
        return Ok((input, first));
    }
    // Consume trailing sink expressions. They are sunk at statement level, but
    // the statement's VALUE is the whole comma list: item assignment binds
    // tighter than `,`, so `my $d = 6, 3` is `(my $d = 6), 3`, and a routine
    // ending in it returns `(6 3)` (Math::Handy's `infix:</%>`). The trailing
    // items are therefore emitted as ONE list headed by the declared scalar,
    // after the declaration so evaluation order is unchanged.
    let decl_name = crate::ast::decl_target_var_name(&first)
        .or_else(|| crate::ast::decl_tail::head_name(&first).map(str::to_string))
        .filter(|n| !n.starts_with(['$', '@', '%', '&']));
    let mut stmts = vec![first];
    let mut r_inner = after_ws;
    if r_inner.starts_with(';') || r_inner.is_empty() || r_inner.starts_with('}') {
        // Trailing comma only, no expressions: the value is still a List, of
        // the declared scalar alone (`sub f { my $x = 5, }` answers `(5,)`).
        if let Some(name) = decl_name
            && !matches!(stmts.as_slice(), [Stmt::Ast(_)])
            && let Some(head) = stmts.pop()
        {
            let list = Expr::ArrayLiteral(vec![Expr::Var(name)]);
            return Ok((r_inner, super::word_logical_split::tail_stmt(head, list)));
        }
        return Ok((r_inner, comma_list(stmts)));
    }
    let (r2, sink_expr) = expression_no_feed(r_inner)?;
    check_sink_expr_two_terms_boundary(&sink_expr, r2)?;
    let mut sinks = vec![sink_expr];
    let mut spans = vec![(r_inner, r2)];
    r_inner = r2;
    loop {
        let (r2, _) = ws(r_inner)?;
        if !r2.starts_with(',') || r2.starts_with(",,") {
            r_inner = r2;
            break;
        }
        let r2 = &r2[1..];
        let (r2, _) = ws(r2)?;
        if r2.starts_with(';') || r2.is_empty() || r2.starts_with('}') {
            r_inner = r2;
            break;
        }
        let start = r2;
        let (r2, sink_expr) = expression_no_feed(r2)?;
        check_sink_expr_two_terms_boundary(&sink_expr, r2)?;
        sinks.push(sink_expr);
        spans.push((start, r2));
        r_inner = r2;
    }
    crate::parser::primary::sunk_spans::note_list(&spans);
    // `my $b = 2, my $c = 3, say "$b $c"` is ONE comma list in rakudo, with the
    // declarations as its leading operands: keep the sinks inside the
    // `CommaDecls` so the RakuAST conversion can put them back.
    if let [Stmt::Ast(node)] = stmts.as_slice()
        && matches!(node.as_ref(), crate::ast::parsed::ParsedStmt::CommaDecls(_))
        && let Some(head) = stmts.pop()
    {
        use crate::ast::parsed::ParsedStmt;
        let mut declarations = ParsedStmt::comma_operands(head);
        declarations.extend(sinks.into_iter().map(Stmt::Expr));
        return Ok((
            r_inner,
            crate::parser::stmt::control::parsed_block::finish_total(ParsedStmt::CommaDecls(
                declarations,
            )),
        ));
    }
    match decl_name {
        Some(name) => {
            let mut items = Vec::with_capacity(sinks.len() + 1);
            items.push(Expr::Var(name));
            items.extend(sinks);
            let list = super::assign::comma_items_expr(items);
            if let [_] = stmts.as_slice() {
                let head = stmts.pop().expect("one statement");
                return Ok((r_inner, super::word_logical_split::tail_stmt(head, list)));
            }
            stmts.push(Stmt::Expr(list));
        }
        None => stmts.extend(sinks.into_iter().map(Stmt::Expr)),
    }
    Ok((r_inner, comma_list(stmts)))
}

/// A declaration followed by sunk list items, as one comma application
/// (`ParsedStmt::CommaDecls`; its lowering is the one place that expands it).
// Cost: O(n), n = size of the statements.
fn comma_list(stmts: Vec<Stmt>) -> Stmt {
    crate::parser::stmt::control::parsed_block::finish_total(
        crate::ast::parsed::ParsedStmt::CommaDecls(stmts),
    )
}

fn is_decl_trailing_or_chain_op(op: &TokenKind) -> bool {
    matches!(op, TokenKind::OrWord | TokenKind::OrElse)
}

fn rewrite_decl_assignment_or_chain(expr: Expr, mut decl_stmt: Stmt) -> Option<Stmt> {
    let mut init = expr;
    let mut tails: Vec<(TokenKind, Expr)> = Vec::new();
    while let Expr::Binary {
        left, op, right, ..
    } = init
    {
        if !is_decl_trailing_or_chain_op(&op) {
            init = Expr::Binary {
                left,
                op,
                right,
                form: Default::default(),
            };
            break;
        }
        tails.push((op, *right));
        init = *left;
    }
    if tails.is_empty() {
        return None;
    }

    if let Stmt::VarDecl { expr, .. } = &mut decl_stmt {
        *expr = init;
    } else {
        return None;
    }

    let mut chain = Expr::DoStmt(Box::new(decl_stmt));
    for (op, right) in tails.into_iter().rev() {
        chain = Expr::Binary {
            left: Box::new(chain),
            op,
            right: Box::new(right),
            form: Default::default(),
        };
    }
    Some(Stmt::Expr(chain))
}
