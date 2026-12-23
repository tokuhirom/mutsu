//! Folding a CORE type name in an `nqp::` operand to its type object at parse
//! time (ADR-0115).
//!
//! A bareword such as `List` in `nqp::bindattr(@r, List, '$!reified', $b)` was
//! resolved at run time, every time, through the untyped path's full bareword
//! chain (`push_bare_word_value_in`): import-alias scans, enum probes, env probes,
//! the type registry. JSON::Fast names `List`, `Array`, `IterationBuffer`,
//! `Map`, `Hash`, `Uni` and `NFD` this way once per container or string, which
//! was 10% of a whole SPDX decode (#9122).
//!
//! In Raku such a name is a lexical lookup settled at compile time: it means
//! the CORE type unless something in the compunit binds the same name. The
//! parser is where that is known, and it already folds the CORE term `Any` to
//! its type object on the same terms (`term_literals::keyword_literal`, #9047).
//! This extends the fold to a fixed list of CORE types, in one position only,
//! an `nqp::` operand, where the type object is plain data: no method call,
//! smartmatch, coercion or trait reads it as a name there.
//!
//! The name is folded only when the compunit binds it nowhere. Every scope the
//! parse leaves hands its bound names to this module ([`note_bound`]), and so
//! does every scope still open at the end. That covers subs, types (including
//! imported ones), enum values, sigilless and constant terms, imported
//! functions and imported value terms. The fold is unit-wide on purpose: a
//! name bound in ANY scope of the unit is not folded anywhere in it. A unit that
//! imports through a run-time `sub EXPORT` hook, whose names no scan can see,
//! folds nothing, exactly as the `Any` fold gives way there.

use std::cell::RefCell;
use std::collections::HashSet;

use crate::ast::{CallArg, Expr};
use crate::symbol::Symbol;

/// The CORE types folded, in byte order (binary-searched). Each resolves to its own type object in a fresh
/// interpreter, as in rakudo (`::(N).^name eq N`, checked against both).
const FOLDABLE: &[&str] = &[
    "Any",
    "Array",
    "Associative",
    "Bag",
    "Blob",
    "Block",
    "Bool",
    "Buf",
    "Callable",
    "Capture",
    "Code",
    "Complex",
    "ComplexStr",
    "Cool",
    "Date",
    "DateTime",
    "Dateish",
    "Duration",
    "Enumeration",
    "Exception",
    "Failure",
    "FatRat",
    "Hash",
    "Instant",
    "Int",
    "IntStr",
    "Iterable",
    "IterationBuffer",
    "List",
    "Map",
    "Match",
    "Mix",
    "Mu",
    "NFC",
    "NFD",
    "NFKC",
    "NFKD",
    "Num",
    "NumStr",
    "Numeric",
    "Pair",
    "Positional",
    "Range",
    "Rat",
    "RatStr",
    "Rational",
    "Real",
    "Scalar",
    "Seq",
    "Set",
    "Slip",
    "Str",
    "Stringy",
    "Sub",
    "Uni",
    "Version",
];

// Cost: O(log n), n = FOLDABLE.len() (kept sorted; a unit test pins it).
fn foldable(name: &str) -> Option<&'static str> {
    FOLDABLE.binary_search(&name).ok().map(|i| FOLDABLE[i])
}

/// What the unit being parsed binds, and whether it may fold at all.
#[derive(Default)]
pub struct UnitFold {
    bound: HashSet<&'static str>,
    /// The caller's type names an `EVAL` seeds its root scope with, which the
    /// unit binds too (ADR-22586 D2). Kept by reference: the fold asks it
    /// about the few names it meets instead of copying every match.
    caller: Option<std::sync::Arc<crate::parser::CallerTypes>>,
    /// Folding is on for the unit being parsed (set by [`begin_unit`]).
    active: bool,
}

thread_local! {
    static UNIT: RefCell<UnitFold> = RefCell::new(UnitFold::default());
}

/// The enclosing unit's record, put back when the unit's parse ends. Parses
/// nest (a module scan parses from inside a `use`).
pub struct UnitGuard(Option<UnitFold>);

impl Drop for UnitGuard {
    fn drop(&mut self) {
        if let Some(saved) = self.0.take() {
            UNIT.with(|u| *u.borrow_mut() = saved);
        }
    }
}

/// Start a unit.
pub fn begin_unit() -> UnitGuard {
    UnitGuard(Some(UNIT.with(|u| {
        std::mem::replace(
            &mut *u.borrow_mut(),
            UnitFold {
                bound: HashSet::new(),
                caller: None,
                active: true,
            },
        )
    })))
}

/// Record a name some scope of the unit binds.
pub fn note_bound(name: &str) {
    if let Some(n) = foldable(name) {
        UNIT.with(|u| {
            u.borrow_mut().bound.insert(n);
        });
    }
}

/// Record that the unit binds every name in `names`: the caller's type names
/// an `EVAL` seeds its root scope with (ADR-22586 D2).
// Cost: O(1).
pub fn note_bound_among(names: &std::sync::Arc<crate::parser::CallerTypes>) {
    UNIT.with(|u| u.borrow_mut().caller = Some(names.clone()));
}

/// Stop folding for the rest of the unit (a `sub EXPORT` import).
pub fn disable_unit() {
    UNIT.with(|u| u.borrow_mut().active = false);
}

fn fold(e: &mut Expr) {
    let Expr::BareWord(name) = e else {
        return;
    };
    let Some(n) = foldable(name) else {
        return;
    };
    let ok = UNIT.with(|u| {
        let u = u.borrow();
        u.active && !u.bound.contains(n) && !u.caller.as_ref().is_some_and(|c| c.contains(n))
    });
    if ok {
        *e = Expr::Literal(crate::ast::Literal::package(Symbol::intern(n)));
    }
}

/// Fold the CORE type barewords among an `nqp::` call's operands.
pub fn fold_nqp_operands(name: Symbol, args: &mut [Expr]) {
    if name.with_str(|n| n.starts_with("nqp::")) {
        args.iter_mut().for_each(fold);
    }
}

/// [`fold_nqp_operands`] for a statement-level call.
pub fn fold_nqp_call_args(name: Symbol, args: &mut [CallArg]) {
    if name.with_str(|n| n.starts_with("nqp::")) {
        for a in args {
            if let CallArg::Positional(e) = a {
                fold(e);
            }
        }
    }
}

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&UNIT, UnitFold::default());
}

#[cfg(test)]
mod tests {
    use super::{FOLDABLE, foldable};

    #[test]
    fn foldable_list_is_sorted_and_unique() {
        assert!(FOLDABLE.windows(2).all(|w| w[0] < w[1]));
    }

    #[test]
    fn foldable_finds_every_listed_name_and_nothing_else() {
        for n in FOLDABLE {
            assert_eq!(foldable(n), Some(*n));
        }
        assert_eq!(foldable("NotACoreType"), None);
        assert_eq!(foldable(""), None);
    }
}
