//! `RakuAST::CompUnit.add-sorry` / `add-worry`: compile-time diagnostics a
//! program queues on the unit being compiled (#15666).
//!
//! rakudo stamps a queued exception with the unit's file and the position of
//! the first token (`SET_FILE_LINE`, `SET_PRE_POST`) and reports every sorry
//! when the compile phase ends -- a lone one as itself, several as the
//! `X::Comp::Group` rendering -- as a `===SORRY!===` and exit code 1. Worries
//! are printed as "Potential difficulties" and compilation goes on. The
//! caller may overwrite the position afterwards, which is what `static` does.

use crate::unit_source_text::{UNITS, active_index};
use crate::value::HostValueExt;
use crate::value::{Value, ValueView};

/// How much of the first line rakudo echoes after the `<HERE>` marker.
const POST_CHARS: usize = 40;

/// Queue `exception` on the innermost unit still in its compile phase and
/// stamp it with the position rakudo gives it. Anything that is not an
/// instance, or a unit past its compile phase, is ignored as rakudo does.
// Cost: O(w + p), w = leading whitespace of the unit, p = POST_CHARS.
pub fn add(exception: &Value, worry: bool) {
    let exception = exception.deref_container();
    let file = crate::unit_source_file::current()
        .map(|file| file.resolve().to_string())
        .unwrap_or_default();
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        let Some(unit) = active_index(&units)
            .and_then(|i| units.get_mut(i))
            .filter(|unit| !unit.compiled)
        else {
            return;
        };
        let (line, post) = first_token(&unit.source);
        if let ValueView::Instance { attributes, .. } = exception.view() {
            attributes.store_through_container("filename", Value::str(file));
            attributes.store_through_container("line", Value::int(line));
            attributes.store_through_container("pre", Value::str("<BOL>".to_string()));
            attributes.store_through_container("post", Value::str(post));
            attributes.store_through_container("is-compile-time", Value::TRUE);
        }
        if worry {
            unit.worries.push(crate::ast::HostValue::new(exception));
        } else {
            unit.sorries.push(crate::ast::HostValue::new(exception));
        }
    });
}

/// Queue a sorry the parser found at byte `at` of `source`, the text of the unit
/// being compiled, stamped with that position (`pre`/`post` around it). `false`
/// when no unit is in its compile phase to report it.
// Cost: O(l + p), l = length of the line, p = POST_CHARS.
pub fn add_parse_sorry(exception: &Value, source: &str, at: usize) -> bool {
    add_placed(exception, source, at, false)
}

/// [`add_parse_sorry`] for a worry, which lets the unit run on.
// Cost: as `add_parse_sorry`.
pub fn add_parse_worry(exception: &Value, source: &str, at: usize) -> bool {
    add_placed(exception, source, at, true)
}

// Cost: O(d + l + p), d = queued diagnostics, l = length of the line,
// p = POST_CHARS.
fn add_placed(exception: &Value, source: &str, at: usize, worry: bool) -> bool {
    let file = crate::unit_source_file::current()
        .map(|file| file.resolve().to_string())
        .unwrap_or_default();
    let at = at.min(source.len());
    let line_start = source[..at].rfind('\n').map_or(0, |i| i + 1);
    let line = 1 + source[..at].matches('\n').count() as i64;
    let before = &source[line_start..at];
    let pre = if before.is_empty() {
        "<BOL>".to_string()
    } else {
        let chars: Vec<char> = before.chars().collect();
        chars[chars.len().saturating_sub(POST_CHARS)..]
            .iter()
            .collect()
    };
    let post: String = source[at..]
        .lines()
        .next()
        .unwrap_or("")
        .chars()
        .take(POST_CHARS)
        .collect();
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        let Some(unit) = active_index(&units)
            .and_then(|i| units.get_mut(i))
            .filter(|unit| !unit.compiled)
        else {
            return false;
        };
        // `$*CU` parses the unit's text once more: the same sorry is found again.
        let same = |other: &Value| match (other.view(), exception.view()) {
            (
                ValueView::Instance { attributes: a, .. },
                ValueView::Instance { attributes: b, .. },
            ) => {
                let (a, b) = (a.as_map(), b.as_map());
                a.contains_key(PARSE_SORRY)
                    && a.get("message").map(|m| m.to_string_value())
                        == b.get("message").map(|m| m.to_string_value())
                    && a.get("line").map(|m| m.to_string_value()) == Some(line.to_string())
                    && a.get("pre").map(|m| m.to_string_value()) == Some(pre.clone())
            }
            _ => false,
        };
        let queue = if worry {
            &mut unit.worries
        } else {
            &mut unit.sorries
        };
        if queue.iter().any(|host| same(host.value())) {
            return true;
        }
        if let ValueView::Instance { attributes, .. } = exception.view() {
            attributes.store_through_container("filename", Value::str(file));
            attributes.store_through_container("line", Value::int(line));
            attributes.store_through_container("pre", Value::str(pre));
            attributes.store_through_container("post", Value::str(post));
            attributes.store_through_container("is-compile-time", Value::TRUE);
            attributes.store_through_container(PARSE_SORRY, Value::TRUE);
        }
        queue.push(crate::ast::HostValue::new(exception.clone()));
        true
    })
}

/// Marks a sorry the parser queued: it is not an `X::Comp` of the program's own,
/// so the report renders its position itself.
pub const PARSE_SORRY: &str = "__mutsu_parse_sorry";

/// A call the unit's CHECK-time pass refuted (#18874). One whose callee (or
/// one of whose `multi` candidates) has a user trait is conditional
/// (ADR-18874): the trait ran at BEGIN time and may have rewritten the
/// signature, so it stands only while each such routine's signature is still
/// as written.
pub struct Refutation {
    pub error: crate::value::RuntimeError,
    /// The name and the parameters as written of each traited routine the
    /// refutation assumed; empty for an unconditional one.
    pub conditions: Vec<(String, Vec<crate::ast::ParamDef>)>,
}

thread_local! {
    /// The refuted calls the unit's CHECK-time pass found (#18874), with the
    /// depth of the unit they belong to: rakudo's optimizer reports them
    /// after the unit's CHECK phasers ran, so they wait for the end of the
    /// compile phase (`RunCheckCode`).
    static DEFERRED_REFUTATIONS: std::cell::RefCell<Option<(usize, Vec<Refutation>)>> =
        const { std::cell::RefCell::new(None) };
}

/// Hold `refutations` until the innermost unit's compile phase ends.
// Cost: O(1).
pub fn defer_refutations(refutations: Vec<Refutation>) {
    let depth = UNITS.with(|units| units.borrow().len());
    DEFERRED_REFUTATIONS.with(|slot| *slot.borrow_mut() = Some((depth, refutations)));
}

/// The refutations [`defer_refutations`] held for the innermost unit.
// Cost: O(1).
pub fn take_deferred_refutations() -> Vec<Refutation> {
    let depth = UNITS.with(|units| units.borrow().len());
    DEFERRED_REFUTATIONS.with(|slot| {
        let mut slot = slot.borrow_mut();
        if slot.as_ref().is_some_and(|(held, _)| *held == depth) {
            slot.take().map(|(_, held)| held).unwrap_or_default()
        } else {
            Vec::new()
        }
    })
}

/// The runtime exceptions a unit's diagnostic queue holds.
// Cost: O(d), d = queued diagnostics.
fn values(queue: Vec<crate::ast::HostValue>) -> Vec<Value> {
    queue
        .into_iter()
        .map(crate::ast::HostValue::into_value)
        .collect()
}

/// The innermost unit's queued `(sorries, worries)`; both queues are emptied.
// Cost: O(d), d = queued diagnostics.
pub fn take() -> (Vec<Value>, Vec<Value>) {
    UNITS.with(|units| {
        units
            .borrow_mut()
            .last_mut()
            .map(|unit| {
                (
                    values(std::mem::take(&mut unit.sorries)),
                    values(std::mem::take(&mut unit.worries)),
                )
            })
            .unwrap_or_default()
    })
}

/// The innermost unit's queued `(sorries, worries)`, left in place
/// (`$*CU.sorries` / `$*CU.worries`).
// Cost: O(d), d = queued diagnostics.
pub fn peek() -> (Vec<Value>, Vec<Value>) {
    UNITS.with(|units| {
        let units = units.borrow();
        active_index(&units)
            .and_then(|i| units.get(i))
            .map(|unit| (values(unit.sorries.clone()), values(unit.worries.clone())))
            .unwrap_or_default()
    })
}

/// Line number (1-based) of the first non-whitespace character of `source`
/// and the first `POST_CHARS` characters from there to the end of that line.
// Cost: O(w + p), w = leading whitespace, p = POST_CHARS.
fn first_token(source: &str) -> (i64, String) {
    let rest = source.trim_start();
    let skipped = &source[..source.len() - rest.len()];
    let line = 1 + skipped.matches('\n').count() as i64;
    let post = rest
        .lines()
        .next()
        .unwrap_or("")
        .chars()
        .take(POST_CHARS)
        .collect();
    (line, post)
}

#[cfg(test)]
mod tests {
    use super::first_token;

    #[test]
    fn position_is_the_first_token() {
        assert_eq!(first_token("use v6;\nsay 1"), (1, "use v6;".to_string()));
        assert_eq!(first_token("\n  # c\nx"), (2, "# c".to_string()));
        let long = "a".repeat(60);
        assert_eq!(first_token(&long), (1, "a".repeat(40)));
        assert_eq!(first_token(""), (1, String::new()));
    }
}
