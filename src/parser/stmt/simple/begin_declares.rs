//! The unit variables a bare parse-time `BEGIN my ...` declares (ADR-18342
//! D5).

use super::begin_at_parse::UNIT_VARS;
use crate::ast::Stmt;

/// Note the variables a bare `BEGIN my $x = EXPR` (or `my ($a, @b) = EXPR`)
/// that ran at parse time
/// declared in the unit, holding what `EXPR` gave (ADR-18342 D5), so later
/// BEGIN-time code reads it. Whether it was one.
// Cost: O(l), l = the values left.
pub(super) fn note_declared_var(
    body: &[Stmt],
    bare: bool,
    left: &[(String, crate::value::Value)],
) -> bool {
    if !bare {
        return false;
    }
    let names: Vec<&String> = match body {
        [Stmt::VarDecl { name, .. }] => vec![name],
        // `BEGIN my ($a, @b) = EXPR` declares each of its variables.
        [Stmt::Ast(node)] => match node.as_ref() {
            crate::ast::parsed::ParsedStmt::SignatureDecl(decl) => {
                decl.vars.iter().map(|var| &var.name).collect()
            }
            _ => return false,
        },
        _ => return false,
    };
    let values: Option<Vec<_>> = names
        .iter()
        .map(|name| left.iter().find(|(var, _)| var == *name))
        .collect();
    let Some(values) = values else {
        return false;
    };
    UNIT_VARS.with(|vars| {
        vars.borrow_mut().extend(
            values
                .into_iter()
                .map(|(name, value)| (name.clone(), Some(value.clone()))),
        );
    });
    true
}
