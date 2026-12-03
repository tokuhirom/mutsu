//! rakudo's "Did you mean" heuristic for undeclared symbols, ported from
//! `RakuAST::Resolver` (`src/Raku/ast/resolver.rakumod`): `levenshtein`,
//! `make_levenshtein_evaluator` and `levenshtein_candidate_heuristic` (#20056).
//!
//! The distance is a weighted edit distance:
//! - A case-only difference costs 0.1, and one sigil for another costs 0.5.
//! - Inserting or deleting `-` or `_` costs 0.5.
//! - Swapping two adjacent characters costs 1.
//!
//! A candidate is offered when that distance, divided by the length of the
//! name looked for, falls in one of three tiers: up to 0.1, up to 0.2, up to
//! 0.35. A candidate whose length differs by 30% or more is not scored. At
//! most five suggestions are kept, nearer tiers first, each tier in the order
//! its candidates were offered.

/// The suggestions for `name` among `candidates`, in the order rakudo builds
/// them. `name` itself and repeated candidates are skipped, as rakudo's
/// scope walk skips a name it has seen.
// Cost: O(min(n, 1000) * l * m), n = candidates, l = chars of `name`,
// m = chars of the longest candidate scored.
pub(crate) fn suggest<'a>(name: &str, candidates: impl IntoIterator<Item = &'a str>) -> Vec<String> {
    let mut evaluator = Evaluator::new(name);
    let mut seen = std::collections::HashSet::new();
    seen.insert(name);
    for candidate in candidates {
        if seen.insert(candidate) {
            evaluator.offer(candidate);
        }
    }
    evaluator.into_suggestions()
}

/// rakudo's `make_levenshtein_evaluator`: candidates offered one at a time,
/// sorted into three distance tiers.
pub(crate) struct Evaluator {
    name: Vec<char>,
    tiers: [Vec<String>; 3],
    found: usize,
    tried: usize,
}

impl Evaluator {
    pub(crate) fn new(name: &str) -> Self {
        Self {
            name: name.chars().collect(),
            tiers: [Vec::new(), Vec::new(), Vec::new()],
            found: 0,
            tried: 0,
        }
    }

    /// Score one candidate. rakudo stops scoring after 20 finds or 1000 tries.
    // Cost: O(l * m), l = chars of the name looked for, m = chars of `candidate`.
    pub(crate) fn offer(&mut self, candidate: &str) {
        self.tried += 1;
        if self.found > 20 || self.tried > 1000 {
            return;
        }
        let len = self.name.len() as f64;
        let cand: Vec<char> = candidate.chars().collect();
        if (cand.len() as f64 - len).abs() >= len * 0.3 {
            return;
        }
        let dist = levenshtein(&self.name, &cand) / len;
        let tier = if dist <= 0.1 {
            0
        } else if dist <= 0.2 {
            1
        } else if dist <= 0.35 {
            2
        } else {
            return;
        };
        self.tiers[tier].push(candidate.to_string());
        self.found += 1;
    }

    /// rakudo's `levenshtein_candidate_heuristic`: at most five suggestions,
    /// and a used nearer tier leaves fewer places for the farther ones.
    // Cost: O(f), f = candidates found.
    pub(crate) fn into_suggestions(self) -> Vec<String> {
        let [near, middle, far] = self.tiers;
        let mut out = Vec::new();
        let mut to_add: i64 = 5;
        let near_found = !near.is_empty();
        let middle_found = !middle.is_empty();
        for s in near {
            if to_add > 0 {
                out.push(s);
            }
            to_add -= 1;
        }
        if near_found {
            to_add -= 1;
        }
        for s in middle {
            if to_add > 0 {
                out.push(s);
            }
            to_add -= 1;
        }
        if middle_found {
            to_add -= 2;
        }
        for s in far {
            if to_add > 0 {
                out.push(s);
            }
            to_add -= 1;
        }
        out
    }
}

/// Whether `c` is a sigil for the change-cost rule.
fn is_sigil(c: char) -> bool {
    matches!(c, '$' | '@' | '%' | '&' | '|')
}

/// The cost of replacing `a` by `b`.
fn change_cost(a: char, b: char) -> f64 {
    if a == b {
        0.0
    } else if a.to_lowercase().eq(b.to_lowercase()) {
        0.1
    } else if is_sigil(a) && is_sigil(b) {
        0.5
    } else {
        1.0
    }
}

/// The cost of inserting or deleting `c`.
fn indel_cost(c: char) -> f64 {
    if c == '-' || c == '_' { 0.5 } else { 1.0 }
}

/// rakudo's `levenshtein`, as a table over suffixes instead of its memoized
/// recursion. Where one string is used up, what remains of the other counts
/// one per character, whatever it holds. An empty string is at distance 0
/// from anything, as in rakudo.
// Cost: O(l * m), l and m = chars of the two strings.
pub(crate) fn levenshtein(a: &[char], b: &[char]) -> f64 {
    let (alen, blen) = (a.len(), b.len());
    if alen == 0 || blen == 0 {
        return 0.0;
    }
    // d[i][j]: the distance from a[i..] to b[j..].
    let mut d = vec![vec![0.0f64; blen + 1]; alen + 1];
    for i in (0..=alen).rev() {
        for j in (0..=blen).rev() {
            if j == blen {
                d[i][j] = (alen - i) as f64;
                continue;
            }
            if i == alen {
                d[i][j] = (blen - j) as f64;
                continue;
            }
            let (ac, bc) = (a[i], b[j]);
            let delete = d[i + 1][j] + indel_cost(ac);
            let insert = d[i][j + 1] + indel_cost(bc);
            let change = d[i + 1][j + 1] + change_cost(ac, bc);
            let mut best = delete.min(insert).min(change);
            if i + 1 < alen && j + 1 < blen && a[i + 1] == bc && b[j + 1] == ac {
                best = best.min(d[i + 2][j + 2] + 1.0);
            }
            d[i][j] = best;
        }
    }
    d[0][0]
}

#[cfg(test)]
mod tests {
    use super::{levenshtein, suggest};

    fn dist(a: &str, b: &str) -> f64 {
        let a: Vec<char> = a.chars().collect();
        let b: Vec<char> = b.chars().collect();
        levenshtein(&a, &b)
    }

    #[test]
    fn weighted_costs() {
        assert_eq!(dist("say", "say"), 0.0);
        assert!((dist("bar", "BAR") - 0.3).abs() < 1e-9);
        assert!((dist("$x", "@x") - 0.5).abs() < 1e-9);
        assert!((dist("ab", "a-b") - 0.5).abs() < 1e-9);
        assert!((dist("sya", "say") - 1.0).abs() < 1e-9);
    }

    #[test]
    fn the_issue_cases() {
        let core = ["&note", "&none", "&print", "&say", "&abs", "Int", "int", "Str"];
        assert_eq!(suggest("$pritn", core), vec!["&print"]);
        assert_eq!(suggest("$nope", core), vec!["&note", "&none"]);
        assert_eq!(suggest("$nt", core), vec!["Int", "int"]);
        assert!(suggest("$sya", core).is_empty());
        assert!(suggest("$abd", core).is_empty());
        assert_eq!(suggest("&sya", core), vec!["&say"]);
    }

    #[test]
    fn tiers_in_offer_order_and_at_most_five() {
        let cands = ["abcdefgXYj", "abcdefghiX", "abcdefghIj"];
        // Two near (one edit, a case change), one middle (two edits).
        assert_eq!(suggest("abcdefghij", cands), vec!["abcdefghiX", "abcdefghIj", "abcdefgXYj"]);
        let many = ["abcdefghiA", "abcdefghiB", "abcdefghiC", "abcdefghiD", "abcdefghiE", "abcdefghiF"];
        assert_eq!(suggest("abcdefghij", many).len(), 5);
    }
}
