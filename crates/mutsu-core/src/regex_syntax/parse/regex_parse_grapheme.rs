//! Re-joining the tokenizer's per-codepoint literals into grapheme atoms.
//!
//! `parse_regex_structural` scans a pattern one `char` at a time, so a cluster
//! written in the source as several codepoints — `क्ष` (`क` U+0915, virama
//! U+094D, `ष` U+0937), or a base character followed by combining marks —
//! arrives as several [`RegexAtom::Literal`] tokens. Rakudo's regex grammar
//! works on graphemes instead: `/क्ष/` is *one* atom, and matching it must
//! consume the whole cluster. This pass restores that view before the pattern
//! is handed to the matcher.

use crate::grapheme_break::UnicodeSegmentation;
use crate::regex_syntax::types::{RegexAtom, RegexQuant, RegexToken};
use unicode_normalization::UnicodeNormalization;

/// Split `text` into one atom per grapheme cluster: a cluster of a single
/// codepoint stays a [`RegexAtom::Literal`], a longer one becomes a
/// [`RegexAtom::LiteralGrapheme`]. Every lowering that turns literal *text*
/// into literal *atoms* goes through here, so `/क्ष/`, `/'क्ष'/` and the
/// source-tree fast path all agree that the cluster is one atom.
pub fn literal_grapheme_atoms(text: &str) -> Vec<RegexAtom> {
    text.graphemes(true)
        .map(|g| {
            let mut chars = g.chars();
            match (chars.next(), chars.next()) {
                (Some(c), None) if c.is_ascii() => RegexAtom::Literal(c),
                // A lone codepoint can still expand under NFC (U+2ADC), and the
                // subject holds the expanded grapheme.
                (Some(c), None) => {
                    let composed: String = std::iter::once(c).nfc().collect();
                    if composed.chars().nth(1).is_some() {
                        RegexAtom::LiteralGrapheme(composed.into())
                    } else {
                        RegexAtom::Literal(c)
                    }
                }
                // Raku strings are NFG, so the subject holds the composed
                // spelling: `"o\x[328]\x[304]"` *is* `"\x[1ED]"`. Compose the
                // pattern's cluster the same way, or the two spellings of one
                // grapheme would fail to match each other.
                _ => {
                    let composed: String = g.nfc().collect();
                    let mut composed_chars = composed.chars();
                    match (composed_chars.next(), composed_chars.next()) {
                        (Some(c), None) => RegexAtom::Literal(c),
                        _ => RegexAtom::LiteralGrapheme(composed.into()),
                    }
                }
            }
        })
        .collect()
}

/// True for a codepoint that makes a run of literals worth re-joining: one that
/// joins the base before it, half a flag, and `\r` before `\n`. Every
/// other codepoint is its own cluster whatever follows it, so a run without one
/// of these needs no re-joining at all.
pub fn can_start_a_longer_grapheme(c: char) -> bool {
    c == '\r'
        || crate::regex_syntax::grapheme::is_grapheme_extend(c)
        || crate::regex_syntax::grapheme::is_regional_indicator(c)
}

/// True for a lone non-ASCII codepoint whose NFC spelling is several codepoints
/// (U+2ADC), which the NFG subject holds as one multi-codepoint grapheme.
fn expands_under_nfc(c: char) -> bool {
    !c.is_ascii() && std::iter::once(c).nfc().nth(1).is_some()
}

/// A token this pass may fold into a neighbouring one: a bare literal with no
/// capture, alias or separator attached. Its quantifier is checked separately —
/// only the last token of a run is allowed to carry one.
fn plain_literal_char(token: &RegexToken) -> Option<char> {
    let RegexAtom::Literal(ch) = token.atom else {
        return None;
    };
    (token.named_capture.is_none()
        && token.secondary_named_capture.is_none()
        && token.hash_capture.is_none()
        && !token.force_list_capture
        && token.separator.is_none())
    .then_some(ch)
}

fn same_flags(a: &RegexToken, b: &RegexToken) -> bool {
    a.ratchet == b.ratchet
        && a.frugal == b.frugal
        && a.from_runtime_interpolation == b.from_runtime_interpolation
}

/// True for a bare, uncaptured `\n` escape (compiled to [`RegexAtom::Newline`]
/// rather than `RegexAtom::Literal('\n')` — see `regex_parse_core.rs`, where
/// `\n` matches any Unicode logical newline, not just a literal LF).
fn plain_newline_token(token: &RegexToken) -> bool {
    matches!(token.atom, RegexAtom::Newline)
        && token.named_capture.is_none()
        && token.secondary_named_capture.is_none()
        && token.hash_capture.is_none()
        && !token.force_list_capture
        && token.separator.is_none()
        && matches!(token.quant, RegexQuant::One)
}

/// Re-join runs of adjacent plain literal tokens whose text spans fewer
/// graphemes than codepoints. A run that is already one grapheme per codepoint
/// — every ASCII pattern — is passed through untouched, so this costs one
/// segmentation pass and changes nothing for the overwhelming majority of
/// patterns.
pub fn merge_grapheme_literal_tokens(
    tokens: Vec<RegexToken>,
    ws_barriers: &[usize],
) -> Vec<RegexToken> {
    if !tokens
        .iter()
        .any(|t| matches!(t.atom, RegexAtom::Literal(ch) if can_start_a_longer_grapheme(ch) || expands_under_nfc(ch)))
    {
        return tokens;
    }

    let mut out: Vec<RegexToken> = Vec::with_capacity(tokens.len());
    let mut rest = tokens.into_iter().peekable();
    // Number of input tokens taken from `rest` so far.
    let mut consumed = 0usize;
    while let Some(first) = rest.next() {
        consumed += 1;
        let Some(ch) = plain_literal_char(&first) else {
            out.push(first);
            continue;
        };
        if !matches!(first.quant, RegexQuant::One) {
            out.push(first);
            continue;
        }
        // Extend the run while the next token is another unquantified plain
        // literal with the same flags. One trailing quantified literal may
        // join: `/क्ष+/` quantifies the whole grapheme, because the grapheme
        // is the atom the `+` applies to.
        let mut text = String::from(ch);
        let mut last = first;
        while let Some(next_ch) = rest
            .peek()
            .filter(|next| same_flags(&last, next))
            .and_then(plain_literal_char)
        {
            let Some(next) = rest.next() else { break };
            consumed += 1;
            let quantified = !matches!(next.quant, RegexQuant::One);
            text.push(next_ch);
            last = next;
            if quantified {
                break;
            }
        }
        // A run ending in `\r` may still be followed by a bare `\n` escape:
        // `\n` compiles to `RegexAtom::Newline` (it matches any logical-newline
        // sequence), not `RegexAtom::Literal('\n')`, so the loop above — which
        // only extends through `Literal` tokens — cannot see it and stops
        // right after the `\r`. Left unpaired, that `\r`'s own atomicity check
        // then rejects it outright: a `Literal` atom may never match only half
        // of the grapheme cluster `grapheme_end` reports ("\r" immediately
        // before "\n" is one CRLF cluster) — so `/\r\n/` failed to match even
        // a literal CRLF (LWP::Simple's ecosystem-parity hang: `\r\n` in
        // `parse_response`'s header-end split silently matched nothing, so the
        // header/body split never found the terminator). Absorbing the `\n`
        // into the same run, exactly as another `Literal` would be, sidesteps
        // that check instead of loosening it for every other cluster it
        // protects.
        // A quantified `\r` (`/Hello\r?\n/`, `Test::Util`'s own line-ending
        // matcher) must NOT be pulled into this merge: the run loop above
        // already stopped right after it *because* it carries a quantifier
        // ("only the last token of a run may"), and folding it into the
        // following `\n` would silently discard that quantifier, turning an
        // optional `\r` into a mandatory one.
        // Rakudo only pairs them when no (insignificant) whitespace sits
        // between the two escapes or right after the `\n`: `/b \r\n c/` and
        // `/\r \n/` do not match `"b\r\nc"`, `/b\r\nc/` does. `ws_barriers`
        // holds the token indices at which the pattern skipped whitespace.
        let pair_index = consumed - 1;
        if text.ends_with('\r')
            && matches!(last.quant, RegexQuant::One)
            && !ws_barriers.contains(&(pair_index + 1))
            && !ws_barriers.contains(&(pair_index + 2))
            && rest
                .peek()
                .is_some_and(|next| plain_newline_token(next) && same_flags(&last, next))
            && let Some(next) = rest.next()
        {
            consumed += 1;
            text.push('\n');
            last = next;
        }

        let atoms = literal_grapheme_atoms(&text);
        if atoms.len() == text.chars().count()
            && atoms.iter().all(|a| matches!(a, RegexAtom::Literal(_)))
        {
            // Nothing merged: emit the run back as it came in. Every token in
            // it was unquantified except possibly the last, which keeps its
            // own quantifier.
            let mut chars = text.chars();
            let tail = chars.next_back();
            for c in chars {
                out.push(RegexToken {
                    atom: RegexAtom::Literal(c),
                    quant: RegexQuant::One,
                    ..last.clone()
                });
            }
            if let Some(c) = tail {
                out.push(RegexToken {
                    atom: RegexAtom::Literal(c),
                    ..last
                });
            }
            continue;
        }

        let count = atoms.len();
        for (i, atom) in atoms.into_iter().enumerate() {
            let quant = if i + 1 == count {
                last.quant.clone()
            } else {
                RegexQuant::One
            };
            out.push(RegexToken {
                atom,
                quant,
                ..last.clone()
            });
        }
    }
    out
}
