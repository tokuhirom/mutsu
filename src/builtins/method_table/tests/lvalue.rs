//! The lvalue rows (ADR-11276 §9.239).

use super::super::lvalue::ROWS;

/// Every lvalue row assigns to a method Rakudo declares on its owner.
#[test]
fn lvalue_rows_are_declared_by_rakudo() {
    let undeclared: Vec<String> = ROWS
        .iter()
        .filter(|row| {
            !crate::builtins::method_introspection::native_method_declared(row.owner, row.name)
        })
        .map(|row| format!("{}.{}", row.owner, row.name))
        .collect();
    assert!(
        undeclared.is_empty(),
        "lvalue rows Rakudo's method-table snapshot does not declare: {undeclared:?}"
    );
}

/// No two lvalue rows claim the same owner and name.
#[test]
fn lvalue_rows_are_unique() {
    for (i, row) in ROWS.iter().enumerate() {
        assert!(
            !ROWS[..i]
                .iter()
                .any(|other| other.owner == row.owner && other.name == row.name),
            "duplicate lvalue row {}.{}",
            row.owner,
            row.name
        );
    }
}
