//! Unit tests for [`super::casefold_eq`].

use super::*;

#[test]
fn texts_that_fold_alike_are_equal() {
    assert!(casefold_eq("STRASSE".chars(), "straße".chars()));
    assert!(casefold_eq("\u{212A}elvin".chars(), "KELVIN".chars()));
    assert!(casefold_eq("ſ".chars(), "S".chars()));
    assert!(casefold_eq("ς".chars(), "Σ".chars()));
    assert!(!casefold_eq("yes".chars(), "yet".chars()));
    // A dotless i is no form of `i`.
    assert!(!casefold_eq("\u{131}".chars(), "I".chars()));
}
