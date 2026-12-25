//! The `our` variables of the unit's packages, for a parse-time `BEGIN`
//! (ADR-20414 B1).
//!
//! A package's `our $x` is a stash entry, which rakudo creates when it
//! parses the declaration: a `BEGIN` after the package reads it as
//! `$Pkg::x`, in its static state (an empty array or hash, an undefined
//! scalar), and what the `BEGIN` writes there is what the package's
//! declaration adopts when it runs. The parser notes each such variable of a
//! package the unit finished at its top level, so that the loader can create
//! the entry before such a `BEGIN` runs.

use crate::ast::Stmt;

thread_local! {
    /// The `our` variables the bodies of the unit's finished top-level
    /// package declarations declare, by the compiler's qualified name
    /// (`Pkg::x`, `@Pkg::a`), each with whether the unit pad models its
    /// static state: plain, with no type, trait, shape or binding
    /// ([`super::begin_at_parse::plain_var_decl_name`]), and the first
    /// segment of its package's name.
    static UNIT_PACKAGE_OURS: std::cell::RefCell<UnitPackageOurs> =
        std::cell::RefCell::new(UnitPackageOurs::default());
}

/// See [`UNIT_PACKAGE_OURS`].
pub(super) type UnitPackageOurs = rustc_hash::FxHashMap<String, (bool, String)>;

/// Note the `our` variables of `stmt`, a finished statement of the unit's top
/// level, when it declares a package by a static name: a `class` or a
/// `module` / `package` / `grammar` block, not a lexical one (whose stash is
/// its own) nor a `unit` one (whose body is the rest of the unit). Only the
/// body's own statements count; a nested package names its variables by a
/// path this does not build.
// Cost: O(b), b = the statements of the declaration's body.
pub(super) fn note_unit_package_ours(stmt: &Stmt) {
    let (name, body) = match stmt {
        Stmt::ClassDecl {
            name,
            name_expr: None,
            is_lexical: false,
            is_unit: false,
            body,
            ..
        } => (name, body),
        Stmt::Package {
            name,
            body,
            is_unit: false,
            is_my: false,
            ..
        } => (name, body),
        _ => return,
    };
    let package = name.resolve();
    let first = package.split("::").next().unwrap_or_default();
    if first.is_empty() || crate::parser::primary::var::is_pseudo_package(first) {
        return;
    }
    UNIT_PACKAGE_OURS.with(|ours| {
        let mut ours = ours.borrow_mut();
        for stmt in body {
            let Stmt::VarDecl {
                name, is_our: true, ..
            } = stmt
            else {
                continue;
            };
            let (sigil, bare) = match name.as_bytes().first() {
                Some(b'@' | b'%') => name.split_at(1),
                _ => ("", name.as_str()),
            };
            let mut mine = stmt.clone();
            if let Stmt::VarDecl { is_our, .. } = &mut mine {
                *is_our = false;
            }
            let plain = super::begin_at_parse::plain_var_decl_name(&mine).is_some();
            ours.insert(
                format!("{sigil}{package}::{bare}"),
                (plain, first.to_string()),
            );
        }
    });
}

/// Whether the compiler's qualified variable `name` is an `our` variable of
/// a package the unit finished at its top level whose static state is
/// modelled: the first segment of the package's name, or `None`.
// Cost: O(1) expected, besides the copy of the segment.
pub(in crate::parser) fn unit_package_our_var(name: &str) -> Option<String> {
    UNIT_PACKAGE_OURS.with(|ours| match ours.borrow().get(name) {
        Some((true, first)) => Some(first.clone()),
        _ => None,
    })
}

/// This module's per-unit thread-local, for
/// [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(super) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&UNIT_PACKAGE_OURS, UnitPackageOurs::default());
}

/// The noted variables, cleared, to save around a nested parse.
// Cost: O(1).
pub(super) fn take_unit_package_ours() -> UnitPackageOurs {
    UNIT_PACKAGE_OURS.with(|ours| std::mem::take(&mut *ours.borrow_mut()))
}

/// Put back what [`take_unit_package_ours`] returned.
// Cost: O(1).
pub(super) fn restore_unit_package_ours(saved: UnitPackageOurs) {
    UNIT_PACKAGE_OURS.with(|ours| *ours.borrow_mut() = saved);
}
