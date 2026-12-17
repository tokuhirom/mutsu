//! `q:nfc'…'`, `q:nfd'…'`, `q:nfkc'…'`, `q:nfkd'…'` across the RakuAST
//! boundary.
//!
//! S02 specifies these quote adverbs as producing the `Uni` subtype they name
//! (`roast/S15-string-types/NF-types.t`). Rakudo 2026.09 has no node for them:
//! its grammar rejects the source (`Unrecognized adverb: :nfc`), and
//! `QuotedString.new(processors => ("nfc",))` dies with "Unsupported quoted
//! string processor". A quote adverb that post-processes the quoted text is
//! what a `QuotedString`'s `processors` already models (`:w` is `words`, `:v`
//! is `val`, `:exec` is `exec`), so mutsu reads the quote as
//!
//! ```text
//! q:nfc'ẛ̣'   QuotedString(processors => ("nfc",), segments => (StrLiteral("ẛ̣"),))
//! ```
//!
//! The parser folds the quote into its `Uni` value while parsing, so the
//! segment holds the normalized text rather than the text as written; lowering
//! normalizes it again, which leaves a normalized text unchanged, and so
//! restores the same value.

use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::ItemView;
use crate::rakuast::lower::{list_field, positional_leaf};
use crate::rakuast::{RakuAstClass, RakuAstNode};

/// The processor naming the normalization `form` (`NFC` → `nfc`).
// Cost: O(1).
pub(crate) fn processor(form: &str) -> Option<&'static str> {
    Some(match form {
        "NFC" => "nfc",
        "NFD" => "nfd",
        "NFKC" => "nfkc",
        "NFKD" => "nfkd",
        _ => return None,
    })
}

/// A `QuotedString` whose only processor is a normalization form, over one
/// literal segment, as the `Uni` literal; `None` for any other string.
// Cost: O(n), n = length of the quoted text.
pub(crate) fn lower(node: &RakuAstNode) -> Option<Result<Expr, ParseFailure>> {
    if node.class != RakuAstClass::QuotedString
        || !node.fields.iter().any(|f| f.name == Some("processors"))
    {
        return None;
    }
    let processors = list_field(node, "processors").ok()?;
    let [processor] = processors else {
        return None;
    };
    let adverb = processor.as_str()?;
    if !matches!(adverb, "nfc" | "nfd" | "nfkc" | "nfkd") {
        return None;
    }
    Some((|| {
        let segments = list_field(node, "segments")?;
        let [segment] = segments else {
            return Err(crate::rakuast::lower::unsupported(node));
        };
        let ItemView::RakuAst(segment) = segment.view() else {
            return Err(crate::rakuast::lower::unsupported(node));
        };
        if segment.class != RakuAstClass::StrLiteral {
            return Err(crate::rakuast::lower::unsupported(node));
        }
        let text = positional_leaf(segment)?;
        let ItemView::Str(text) = text.view() else {
            return Err(crate::rakuast::lower::unsupported(node));
        };
        crate::parser::normalized_quote(adverb, text)
            .ok_or_else(|| crate::rakuast::lower::unsupported(node))
    })())
}
