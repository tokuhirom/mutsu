//! How the VM knows whether a `next`/`last`/`redo` has a loop to act on.
//!
//! In rakudo a loop-control statement that finds no construct to act on is an
//! ordinary, catchable exception at the point it is raised:
//!
//! ```raku
//! try { my $i; { $i++; next; $i--; } };
//! say $!.^name;      # X::ControlFlow
//! say $!.illegal;    # next
//! say $!.enclosing;  # loop construct
//! ```
//!
//! mutsu raises a *control signal*, and `try`/`CATCH` deliberately pass control
//! signals through, so the signal escaped every handler and surfaced only at the
//! top of the program — uncatchable.
//!
//! The discriminator cannot be static. A control signal legitimately crosses
//! routine and `EVAL` boundaries (`sub f { next }; for 1..3 { f() }` iterates
//! three times, in rakudo and in mutsu), so neither "there is no lexically
//! enclosing loop" nor "we crossed a call frame" is the question. The question
//! is dynamic: **is there a construct on the dynamic chain right now that would
//! handle the signal?**
//!
//! So every construct that handles one raises this depth for the dynamic extent
//! in which it would catch, and the raise site consults it. A thread-local with
//! an RAII guard, rather than a field on `Interpreter`, for two reasons: the
//! guard needs no borrow of `self` (the handler sites are deep inside loops that
//! already hold `&mut self`), and `Drop` makes it correct on every early return
//! and `?` — a hand-written decrement would have to be repeated at each of the
//! dozens of exits and a single missed one turns a working `next` into a thrown
//! exception. A control signal never crosses a thread, so per-thread state is
//! the right scope.
//!
//! **The sweep has to stay complete.** A construct that catches
//! `is_next()`/`is_last()`/`is_redo()` without holding a guard will still catch
//! the signal *if one is raised* — but the raise site will have converted it to
//! an exception first, silently breaking that loop. `git grep -l
//! 'is_next()\|is_last()\|is_redo()'` is the checklist.

use std::cell::{Cell, RefCell};

thread_local! {
    static LOOP_HANDLER_DEPTH: Cell<usize> = const { Cell::new(0) };
    /// The labels of the running loops that have one, innermost last. `None`
    /// stands for a loop that does not know its label: it takes every signal.
    static LOOP_LABELS: RefCell<Vec<Option<String>>> = const { RefCell::new(Vec::new()) };
}

/// True while a running loop has `label`, or may have it.
// Cost: O(l), l = running loops with a label.
fn labeled_loop_in_scope(label: &str) -> bool {
    LOOP_LABELS.with(|labels| {
        labels
            .borrow()
            .iter()
            .rev()
            .any(|known| known.as_deref().is_none_or(|known| known == label))
    })
}

/// True while some construct on the dynamic chain would handle a loop-control
/// signal. Consulted by the `Last`/`Next`/`Redo` opcodes.
pub(crate) fn loop_handler_in_scope() -> bool {
    LOOP_HANDLER_DEPTH.with(|d| d.get() > 0)
}

/// How many loop-control handlers are on the dynamic chain now. A loop that
/// records where it caught a `last` (`Interpreter::map_grep_last_depth`)
/// stamps it with this, so a caller can tell its own loop's `last` from one
/// a nested loop caught.
// Cost: O(1).
pub(crate) fn loop_handler_depth() -> usize {
    LOOP_HANDLER_DEPTH.with(Cell::get)
}

/// Raises the loop-control handler depth until dropped.
pub(crate) struct LoopHandlerGuard {
    /// Whether the guard put an entry on `LOOP_LABELS`.
    has_label: bool,
}

impl LoopHandlerGuard {
    pub(crate) fn new() -> Self {
        LOOP_HANDLER_DEPTH.with(|d| d.set(d.get() + 1));
        Self { has_label: false }
    }

    /// The guard of a loop with this label, if it has one.
    // Cost: O(n), n = length of the label.
    pub(crate) fn labeled(label: &Option<String>) -> Self {
        let mut guard = Self::new();
        if label.is_some() {
            guard.push_label(label.clone());
        }
        guard
    }

    /// The guard of a loop whose label is not at hand.
    // Cost: O(1).
    pub(crate) fn any_label() -> Self {
        let mut guard = Self::new();
        guard.push_label(None);
        guard
    }

    // Cost: O(1) amortized.
    fn push_label(&mut self, label: Option<String>) {
        LOOP_LABELS.with(|labels| labels.borrow_mut().push(label));
        self.has_label = true;
    }
}

impl Drop for LoopHandlerGuard {
    fn drop(&mut self) {
        LOOP_HANDLER_DEPTH.with(|d| d.set(d.get().saturating_sub(1)));
        if self.has_label {
            LOOP_LABELS.with(|labels| labels.borrow_mut().pop());
        }
    }
}

/// The error a `last` / `next` / `redo` raises: the control signal carrying
/// `label` (`None` for the innermost loop) when a loop construct is on the
/// dynamic chain (for a label: a loop with that label), the catchable
/// `X::ControlFlow` otherwise. Shared by the
/// `Last`/`Next`/`Redo` opcodes, the `next(Label)` routine form and the
/// `Label.next` method, so every spelling of a loop-control raise agrees.
// Cost: O(1); with a label O(l), l = running loops with a label.
pub(crate) fn loop_control_signal(
    control: crate::value::Control,
    label: Option<String>,
) -> crate::value::RuntimeError {
    use crate::value::{Control, RuntimeError};
    let word = match control {
        Control::Last => "last",
        Control::Next => "next",
        _ => "redo",
    };
    let handled = match label.as_deref() {
        Some(label) => labeled_loop_in_scope(label),
        None => loop_handler_in_scope(),
    };
    if !handled {
        let illegal = if label.is_some() {
            format!("labeled {word}")
        } else {
            word.to_string()
        };
        let mut err = RuntimeError::control_flow_illegal(control, &illegal, "loop construct");
        // The loops it passes are not the one it names.
        err.label = label;
        return err;
    }
    let mut sig = match control {
        Control::Last => RuntimeError::last_signal(),
        Control::Next => RuntimeError::next_signal(),
        _ => RuntimeError::redo_signal(),
    };
    sig.label = label;
    sig
}
