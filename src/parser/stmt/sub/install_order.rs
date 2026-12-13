//! When a `multi` candidate of the unit is installed, relative to the modules
//! loaded at parse time (ADR-17558 slice 5b).
//!
//! rakudo installs a candidate when the parser reaches it, so one the unit
//! declares before `use M` ranks before the candidates `M` exports and one
//! declared after it ranks after them (an equal-narrowness tie goes to the
//! earlier one). mutsu registers the unit's candidates when the unit runs, so
//! a candidate of the program's top level takes its stamp from the parse
//! instead: the loader reserves it as the parser finishes the declaration, and
//! the registration uses it (`compile_time_loader::PARSE_DECL_ORDER_TRAIT`).
//!
//! A candidate that gets no stamp (a module's compile, an `EVAL`, a nested
//! scope, a package body, a shape the RakuAST finalization rebuilds) keeps the
//! transitional rule of ADR-17558 §7.6: a `use` after it loads in the
//! BEGIN-time prologue, after the candidate is registered. So does a `proto`
//! in those places; one at the program's top level ranks nothing and needs no
//! stamp, so it holds no `use` back (§7.14).

use crate::ast::{Expr, Stmt};
use crate::parser::parse_result::PResult;
use crate::value::Value;

/// Stamp the `multi` declaration `parsed` the parser just finished with its
/// installation order, or note it as a compile-time effect a later `use`
/// must not overtake.
// Cost: O(1).
pub(super) fn note_multi_installed(parsed: PResult<'_, Stmt>) -> PResult<'_, Stmt> {
    let (rest, mut stmt) = parsed?;
    let stamp = stampable(&stmt)
        .then(crate::compile_time_loader::reserve_decl_order)
        .flatten();
    let nested_candidate = nested_program_candidate(&stmt);
    match (stamp, &mut stmt) {
        (Some(order), Stmt::SubDecl { custom_traits, .. }) => custom_traits.push((
            crate::compile_time_loader::PARSE_DECL_ORDER_TRAIT.to_string(),
            Some(Expr::Literal(crate::ast::Literal::from(Value::int(
                order as i64,
            )))),
        )),
        // A candidate of a block or a routine of the program is lexical to
        // it: a closed `BEGIN` after it reaches it only by its name, which
        // the scope binds, so that `BEGIN` waits for the prologue anyway
        // (ADR-20414). Only a later `use` must not overtake it.
        _ if nested_candidate => {
            // How deep its scope is nested: the innermost declaring scope of
            // a family anchors the family's `.wrap` chain (#20983).
            if let Stmt::SubDecl { custom_traits, .. } = &mut stmt {
                custom_traits.push((
                    crate::compile_time_loader::PARSE_SCOPE_DEPTH_TRAIT.to_string(),
                    Some(Expr::Literal(crate::ast::Literal::from(Value::int(
                        crate::parser::stmt::simple::scope_depth() as i64,
                    )))),
                ));
                // Where the parse reached it, on the scale the program's
                // top-level candidates are stamped on: the scope's family is
                // derived at its first candidate, so an outer candidate
                // declared after that point is not in it (#21049).
                if let Some(order) = crate::compile_time_loader::reserve_decl_order() {
                    custom_traits.push((
                        crate::compile_time_loader::PARSE_SCOPE_ORDER_TRAIT.to_string(),
                        Some(Expr::Literal(crate::ast::Literal::from(Value::int(
                            order as i64,
                        )))),
                    ));
                }
            }
            crate::parser::stmt::simple::note_unit_use_order_effect();
        }
        _ => {
            crate::parser::stmt::simple::trace_effect_reason("a multi not installed at parse time");
            crate::parser::stmt::simple::note_unit_compile_time_effect();
        }
    }
    // A closed `BEGIN` after a candidate reaches it only by its name, which
    // keeps that `BEGIN` in the prologue anyway (the unit provides the name).
    // An operator candidate is reached by the operator, which names nothing.
    // The loader installs the family of a plain one of the program's top
    // level, or of a scope around a nested `BEGIN`, for every `BEGIN`'s run
    // (`scope_operator_names`); any other one makes the `BEGIN` wait for the
    // prologue, which registers it (ADR-17558 §7.12, ADR-20414). A nested
    // scope's one also changes what the methods of a class the scope
    // declares later mean: such a class is not composed at parse time
    // (`nested_parent_rebound`, #20885).
    if let Stmt::SubDecl { name, .. } = &stmt
        && is_operator_routine_name(name.resolve().as_str())
        && !((stamp.is_some() || nested_candidate)
            && crate::parser::stmt::simple::begin_scope_multis::is_modelled_member(&stmt))
    {
        crate::parser::stmt::simple::trace_effect_reason("an operator multi declaration");
        crate::parser::stmt::simple::note_unit_prologue_effect();
    }
    Ok((rest, stmt))
}

/// Whether `name` is an operator's categorical routine name (`infix:<+>`).
// Cost: O(1).
pub(crate) fn is_operator_routine_name(name: &str) -> bool {
    [
        "infix:",
        "prefix:",
        "postfix:",
        "circumfix:",
        "postcircumfix:",
    ]
    .iter()
    .any(|category| name.starts_with(category))
}

/// Note a `proto` declaration the parser has reached (see the module docs);
/// `rest` is the source after its `proto` keyword, `is_our` whether it was
/// spelled `our proto`.
// Cost: O(1).
pub(crate) fn note_proto_installed(rest: &str, is_our: bool) {
    let installs_at_parse = !crate::parser::stmt::simple::in_nested_scope()
        && crate::parser::stmt::simple::statement_package().is_none()
        && !crate::parser::in_fragment_parse()
        && crate::compile_time_loader::installs_at_parse();
    // A routine proto of a block or a routine of the program is lexical to
    // it, as its candidates are (`nested_program_candidate`): a closed
    // `BEGIN` after it reaches it only by its name, through the family the
    // loader installs for that `BEGIN`'s run (ADR-20414). Only a later `use`
    // must not overtake it.
    let routine_proto = ["token", "rule", "regex", "method", "submethod"]
        .iter()
        .all(|kind| crate::parser::stmt::keyword(kind, rest).is_none());
    if !installs_at_parse
        && routine_proto
        && !is_our
        && crate::parser::stmt::simple::in_nested_scope()
        && !crate::parser::stmt::simple::in_package_body()
        && crate::parser::stmt::simple::statement_package().is_none()
        && !crate::parser::in_fragment_parse()
        && crate::compile_time_loader::installs_at_parse()
    {
        crate::parser::stmt::simple::note_unit_use_order_effect();
    } else if !installs_at_parse {
        crate::parser::stmt::simple::trace_effect_reason("a proto not installed at parse time");
        crate::parser::stmt::simple::note_unit_compile_time_effect();
    }
    // As for a `multi` (`note_multi_installed`): only an operator's proto
    // changes what a closed `BEGIN` after it reaches without naming it.
    let name = rest.strip_prefix("sub").map_or(rest, str::trim_start);
    if is_operator_routine_name(name) {
        crate::parser::stmt::simple::trace_effect_reason("an operator proto declaration");
        crate::parser::stmt::simple::note_unit_prologue_effect();
    }
}

/// Whether `stmt` is a plain `multi` candidate of a block or a routine of the
/// program, outside any package body: lexical to its scope (see
/// `note_multi_installed`).
// Cost: O(1).
fn nested_program_candidate(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::SubDecl {
            name_expr: None,
            scope: crate::ast::SubScope::My | crate::ast::SubScope::WrittenMy,
            ..
        }
    ) && crate::parser::stmt::simple::in_nested_scope()
        && !crate::parser::stmt::simple::in_package_body()
        && crate::parser::stmt::simple::statement_package().is_none()
        && !crate::parser::in_fragment_parse()
        && crate::compile_time_loader::installs_at_parse()
}

/// Whether `stmt` is a candidate of the unit's top level outside any package
/// whose declaration the RakuAST finalization keeps as the parser built it
/// (`rakuast::carried`), so the stamp reaches its registration.
// Cost: O(1).
fn stampable(stmt: &Stmt) -> bool {
    let Stmt::SubDecl {
        name_expr,
        associativity,
        precedence_trait,
        signature_alternates,
        ..
    } = stmt
    else {
        return false;
    };
    name_expr.is_none()
        && associativity.is_none()
        && precedence_trait.is_none()
        && signature_alternates.is_empty()
        && !crate::parser::stmt::simple::in_nested_scope()
        && crate::parser::stmt::simple::statement_package().is_none()
        && !crate::parser::in_fragment_parse()
}
