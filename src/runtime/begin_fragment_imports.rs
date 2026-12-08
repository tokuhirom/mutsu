//! Whether the code running is a parse-time `BEGIN`'s fragment (ADR-20414).
//!
//! The program's own top-level `use`, imported while the parse goes on, keeps
//! every multi family it imports on the registry: the parse has not yet seen
//! the `multi`s the unit declares after it, which the run's import set names
//! (`LexicalImportCapture::families_on_registry`). A parse-time `BEGIN`'s
//! fragment repeats the `use`s ahead of it under its own import set, which no
//! later declaration of the unit joins: a `BEGIN` sees only what the parse
//! has reached, as on rakudo. So the fragment's import binds the families in
//! that set, as the run does, and an operator they shadow (a `proto
//! infix:<div>`) dispatches to the imported candidates alone (#20510).

use std::cell::Cell;

thread_local! {
    static BEGIN_FRAGMENT_RUN: Cell<bool> = const { Cell::new(false) };
}

/// Whether a parse-time `BEGIN`'s fragment is running (see the module docs).
// Cost: O(1).
pub(crate) fn in_begin_fragment_run() -> bool {
    BEGIN_FRAGMENT_RUN.with(Cell::get)
}

/// Run `run`, a parse-time `BEGIN`'s fragment, with
/// [`in_begin_fragment_run`] true, restoring it after.
// Cost: O(1) besides `run`.
pub(crate) fn with_begin_fragment_run<T>(run: impl FnOnce() -> T) -> T {
    let saved = BEGIN_FRAGMENT_RUN.with(|flag| flag.replace(true));
    let result = run();
    BEGIN_FRAGMENT_RUN.with(|flag| flag.set(saved));
    result
}
