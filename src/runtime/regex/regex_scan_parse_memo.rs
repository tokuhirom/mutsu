//! The parse a match loop reuses across its iterations.
//!
//! A global substitution (`s:g///`) finds its matches one at a time from a
//! pattern *text*, and each find used to parse that text again. For a static
//! pattern (one that names no variable) the parse is served from
//! `REGEX_PARSE_CACHE`, but the hit itself was the cost: a scan of the
//! pattern text to decide it is static, then a hash of the text into the
//! cache, ~800 instructions per match, more than matching a short pattern.
//!
//! [`ScanParseMemo`] keeps the first parse for the rest of the loop, under the
//! very key the cache uses: the current package and `TOKEN_DEFS_GEN`. When
//! either changes between finds (code run by the match declared a token, or
//! changed the package), the memo parses again, as the cache would. A pattern
//! that is not static is parsed on every find, as before: its plain scalars
//! are read at match time (ADR-12917), and a find is a match.

use super::super::*;
use crate::runtime::regex_types::RegexPattern;
use std::sync::Arc;

/// A pattern text's parse, reused while its cache key holds. See the module
/// documentation.
#[derive(Default)]
pub(crate) struct ScanParseMemo {
    /// The text is static, decided on the first find; `None` before it.
    is_static: Option<bool>,
    /// The parse and the (package, token generation) it was made under.
    parsed: Option<(Arc<RegexPattern>, Symbol, u64)>,
}

impl Interpreter {
    /// `pattern`'s parse for one find of a match loop: the memo's, while the
    /// package and the token-registry generation are the ones it was parsed
    /// under and the pattern is static; otherwise a fresh
    /// [`Self::parse_regex_for_match`], remembered when static.
    // Cost: O(1) on a reuse; otherwise the parse (cached for a static pattern).
    pub(crate) fn parse_regex_for_scan(
        &mut self,
        pattern: &str,
        memo: &mut ScanParseMemo,
    ) -> Option<Arc<RegexPattern>> {
        let is_static = *memo
            .is_static
            .get_or_insert_with(|| crate::runtime::regex_parse::regex_pattern_is_static(pattern));
        // A qq atom's fallback parse is never cached, so it is not memoized.
        if !is_static || super::super::regex_qq_array_interp::in_regex_qq_fallback_parse() {
            return self.parse_regex_for_match(pattern);
        }
        let package = self.current_package_sym();
        let generation =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        if let Some((parsed, p, g)) = &memo.parsed
            && *p == package
            && *g == generation
        {
            return Some(Arc::clone(parsed));
        }
        let parsed = self.parse_regex_for_match(pattern)?;
        memo.parsed = Some((Arc::clone(&parsed), package, generation));
        Some(parsed)
    }
}
