//! Small constructors and name tests the structural regex parser shares with
//! the matcher (#20250); `runtime::regex::regex_helpers` re-exports them.

use super::types::{RegexAtom, RegexPattern, RegexPatternSyntax, RegexQuant, RegexToken};
use std::sync::Arc;

/// Normalize a `<name>` / `<.name>` / `<&name>` subrule lookup name and check
/// whether it names the `ws` rule (implicit sigspace or an explicit `<.ws>` /
/// `<ws>` / method-form lookup). Shared between the regex parser's own
/// `<.ws>`-detection (`regex_parse_core.rs`'s `token_is_ws_like`, which needs
/// this to classify a token as ws-like at parse time) and the LTM
/// declarative-prefix mode's atom classifier (ADR-0022 §4.2: `ws` terminates
/// the prefix, same as an explicit code block).
pub fn named_lookup_is_ws(name: &str) -> bool {
    let mut raw = name.trim();
    if let Some(stripped) = raw.strip_prefix('.') {
        raw = stripped.trim();
    }
    if let Some(stripped) = raw.strip_prefix('&') {
        raw = stripped.trim();
    }
    raw == "ws"
}

/// Wrap an already-parsed `RegexPattern` in a single-token pattern whose atom
/// is `RegexAtom::CaptureIsolatedGroup` — a sub-match that resolves its OWN
/// captures normally (so a backreference inside `pattern` to its own capture
/// still works — verified against real `raku`: `rx/ $<b>=(\w+) " " $<b> /`
/// invoked via `<$var>` still matches its repeated boundary), but does not
/// publish any positional or named capture into the caller's numbering (a
/// `<$var>`-family call gets its own discarded `Match` object in Raku). See
/// `todo/tickets/stored-regex-loses-its-defining-scope-lexicals.md` bug 2.
pub fn wrap_capture_isolated(pattern: RegexPattern) -> RegexPattern {
    let (ignore_case, ignore_mark) = (pattern.ignore_case, pattern.ignore_mark);
    wrap_capture_isolated_atom(
        RegexAtom::CaptureIsolatedGroup(pattern),
        ignore_case,
        ignore_mark,
    )
}

/// [`wrap_capture_isolated`], but the interpolated `Regex` value closed over
/// `scope` of its own (issue #8951) — see
/// `RegexAtom::CaptureIsolatedGroupScoped`'s doc comment.
pub fn wrap_capture_isolated_scoped(
    pattern: RegexPattern,
    scope: Arc<crate::value::ValueMap>,
) -> RegexPattern {
    let (ignore_case, ignore_mark) = (pattern.ignore_case, pattern.ignore_mark);
    wrap_capture_isolated_atom(
        RegexAtom::CaptureIsolatedGroupScoped(pattern, scope),
        ignore_case,
        ignore_mark,
    )
}

fn wrap_capture_isolated_atom(
    atom: RegexAtom,
    ignore_case: bool,
    ignore_mark: bool,
) -> RegexPattern {
    RegexPattern::from_syntax(RegexPatternSyntax {
        tokens: vec![RegexToken {
            atom,
            quant: RegexQuant::One,
            named_capture: None,
            secondary_named_capture: None,
            hash_capture: None,
            force_list_capture: false,
            ratchet: false,
            frugal: false,
            separator: None,
            from_runtime_interpolation: false,
            subrule_call_capture: false,
            sym_literal_capture: false,
            keeps_backtracking: false,
        }],
        anchor_start: false,
        anchor_end: false,
        ignore_case,
        ignore_mark,
        exact_mark: false,
    })
}
