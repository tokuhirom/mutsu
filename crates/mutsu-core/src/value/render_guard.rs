//! Stack guard for the recursive value renderers (#11217).
//!
//! `.Str`, `.gist` and `.raku` of a nested `Array` / `Hash` / `Pair` recurse
//! once per level, as plain `fn(&Value) -> String` functions with no
//! interpreter and no `Result`. A structure built at run time
//! (`$a = 1 => $a` a hundred thousand times) walked the thread off its native
//! stack and aborted the process, inside a single method call -- out of reach
//! of the ADR-0100 call-boundary guard.
//!
//! The renderers call [`render_on_fresh_segment`] on entering a container.
//! When the thread is within its ADR-0100 reserve, a thread that may grow
//! renders the subtree on a fresh stack segment (ADR-17392); any other stops
//! descending (yielding [`TRUNCATED`] for that subtree) and the overflow is
//! recorded on the thread. Whoever turns the rendered string into a Raku result -- the
//! method-row dispatcher, `say` / `put` / `print` -- calls
//! [`take_render_overflow`] and raises the catchable "Too deep recursion"
//! error instead of using the truncated text. rakudo grows its stack on the
//! heap and eventually fails with an out-of-memory exception; a catchable
//! error is the closest equivalent that never crashes.

use std::cell::Cell;
use std::sync::atomic::{AtomicBool, Ordering};

/// Placeholder for a subtree the renderer did not descend into. Never reaches
/// the user: the overflow it marks is raised as an error first.
pub const TRUNCATED: &str = "...";

/// Set once any thread has recorded an overflow, so the common
/// [`take_render_overflow`] costs one relaxed load and no thread-local access.
static ANY_OVERFLOW: AtomicBool = AtomicBool::new(false);

thread_local! {
    /// This thread truncated a render that nobody has reported yet.
    static OVERFLOWED: Cell<bool> = const { Cell::new(false) };
}

/// When the native stack runs low at a container: `Some` of the subtree
/// rendered on a fresh stack segment -- `render` is the renderer called again
/// for this node (ADR-17392) -- or, when the thread may not grow, of the
/// truncation marker with the overflow recorded (see the module docs).
/// `None` while there is headroom: render here.
// Cost: O(1) plus `render` when it runs.
#[inline]
pub fn render_on_fresh_segment(render: impl FnOnce() -> String) -> Option<String> {
    on_fresh_segment(render, || TRUNCATED.to_string())
}

/// [`render_on_fresh_segment`] for any other pure walk over nested values (a
/// comparison, a flattening): `cut` is what the subtree answers when the thread
/// may not grow. Whoever has a `Result` to give calls [`check_render`].
// Cost: O(1) plus `walk` when it runs.
#[inline]
pub fn on_fresh_segment<T>(walk: impl FnOnce() -> T, cut: impl FnOnce() -> T) -> Option<T> {
    if !crate::native_stack::headroom_exhausted() {
        return None;
    }
    Some(match crate::native_stack::take_segment() {
        Some(segment) => segment.run(walk),
        None => {
            OVERFLOWED.with(|c| c.set(true));
            ANY_OVERFLOW.store(true, Ordering::Relaxed);
            cut()
        }
    })
}

/// Whether a walk of this thread was cut short and nobody has reported it yet.
// Cost: O(1).
#[inline]
pub fn overflow_pending() -> bool {
    ANY_OVERFLOW.load(Ordering::Relaxed) && OVERFLOWED.with(Cell::get)
}

/// Consume this thread's pending render overflow, if any.
// Cost: O(1).
#[inline]
pub fn take_render_overflow() -> bool {
    ANY_OVERFLOW.load(Ordering::Relaxed) && OVERFLOWED.with(|c| c.replace(false))
}

/// The catchable error a truncated render is reported as.
pub fn render_overflow_error() -> crate::value::RuntimeError {
    crate::value::RuntimeError::typed_msg(
        "X::AdHoc",
        crate::native_stack::DEEP_RECURSION_MESSAGE.to_string(),
    )
}

/// `result`, or the overflow error when the render that produced it was
/// truncated.
// Cost: O(1).
#[inline]
pub fn check_render<T>(
    result: Result<T, crate::value::RuntimeError>,
) -> Result<T, crate::value::RuntimeError> {
    if take_render_overflow() {
        return Err(render_overflow_error());
    }
    result
}
