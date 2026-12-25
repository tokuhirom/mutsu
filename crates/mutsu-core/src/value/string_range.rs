//! The strings between two string endpoints, as `Range` iterates them.
//!
//! Rakudo walks a string range the way the sequence operator does: two single
//! characters step through the codepoints, two strings of one length step each
//! character on its own (`"aa".."bb"` is `aa ab ba bb`), and strings of
//! different lengths step by `.succ` or `.pred` until the next string is past
//! the end in string order. So `"1".."10"` is `1` alone, because `"2"` sorts
//! after `"10"`, and `"8".."11"` has no element at all.

use super::str_increment::{string_pred_checked, string_succ};

/// `.pred` of a string that has none (`"a"`, `"a0"`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DecrementOutOfRange;

enum Steps {
    Done,
    /// The last string has no `.pred`: the next one asked for is an error.
    Failed,
    /// One character range per position, the rightmost varying fastest.
    /// `at` counts the steps taken from `from` in every position.
    Positions {
        from: Vec<char>,
        to: Vec<char>,
        at: Vec<char>,
    },
    /// `.succ` (`up`) or `.pred` until the next string is past `to`.
    Ordered {
        at: String,
        to: String,
        up: bool,
    },
}

/// The walk from one string to another; see the module documentation.
pub struct StringSteps {
    steps: Steps,
    /// Whether the end itself is left out.
    without_end: bool,
}

/// The next character from `at` towards `to`, skipping the surrogates.
// Cost: O(1).
fn char_towards(at: char, to: char) -> Option<char> {
    if at < to {
        (at..=to).nth(1)
    } else {
        (to..at).next_back()
    }
}

impl StringSteps {
    // Cost: O(n), n = characters of the endpoints.
    pub fn new(from: &str, to: &str, without_end: bool) -> Self {
        let (a, b): (Vec<char>, Vec<char>) = (from.chars().collect(), to.chars().collect());
        // Characters stepped position by position reach the end only as the
        // last of all combinations, where rakudo no longer looks at `^`.
        let without_end = without_end && (a.len() < 2 || a.len() != b.len() || from == to);
        let steps = if a.len() == b.len() {
            Steps::Positions {
                at: a.clone(),
                from: a,
                to: b,
            }
        } else {
            Steps::Ordered {
                at: from.to_string(),
                to: to.to_string(),
                up: from < to,
            }
        };
        Self { steps, without_end }
    }

    fn empty() -> Self {
        Self {
            steps: Steps::Done,
            without_end: false,
        }
    }
}

impl Iterator for StringSteps {
    type Item = Result<String, DecrementOutOfRange>;

    // Cost: O(n), n = characters of the current string.
    fn next(&mut self) -> Option<Self::Item> {
        match &mut self.steps {
            Steps::Done => None,
            Steps::Failed => {
                self.steps = Steps::Done;
                Some(Err(DecrementOutOfRange))
            }
            Steps::Positions { from, to, at } => {
                let current: String = at.iter().collect();
                let mut stepped = false;
                for i in (0..at.len()).rev() {
                    if let Some(next) = char_towards(at[i], to[i]) {
                        at[i] = next;
                        stepped = true;
                        break;
                    }
                    at[i] = from[i];
                }
                if !stepped {
                    self.steps = Steps::Done;
                    if self.without_end {
                        return None;
                    }
                }
                Some(Ok(current))
            }
            Steps::Ordered { at, to, up } => {
                if at == to && self.without_end {
                    self.steps = Steps::Done;
                    return None;
                }
                let current = std::mem::take(at);
                let next = if current == *to {
                    None
                } else if *up {
                    let next = string_succ(&current);
                    (next <= *to && next.chars().count() <= to.chars().count()).then_some(next)
                } else {
                    match string_pred_checked(&current) {
                        Some(next) => (next >= *to).then_some(next),
                        None => {
                            self.steps = Steps::Failed;
                            return Some(Ok(current));
                        }
                    }
                };
                match next {
                    Some(next) => *at = next,
                    None => self.steps = Steps::Done,
                }
                Some(Ok(current))
            }
        }
    }
}

/// The elements of the string range `from..to` with its exclusions.
// Cost: O(n) to start, O(n) for each element, n = characters of an endpoint.
pub fn string_range(from: &str, to: &str, excl_start: bool, excl_end: bool) -> StringSteps {
    if from > to {
        return StringSteps::empty();
    }
    if !excl_start {
        return StringSteps::new(from, to, excl_end);
    }
    let mut chars = from.chars();
    if let (Some(first), None) = (chars.next(), chars.next())
        && to.chars().count() == 1
        && let Some(end) = to.chars().next()
    {
        return match char_towards(first, end) {
            Some(next) => StringSteps::new(next.encode_utf8(&mut [0; 4]), to, excl_end),
            None => StringSteps::empty(),
        };
    }
    StringSteps::new(&string_succ(from), to, excl_end)
}

/// The elements of `(from..to).reverse`: a walk of its own from the end, not
/// the elements of [`string_range`] turned round (`("1".."10").reverse` is
/// `10` alone).
// Cost: O(n) to start, O(n) for each element, n = characters of an endpoint.
pub fn string_range_reversed(
    from: &str,
    to: &str,
    excl_start: bool,
    excl_end: bool,
) -> Result<StringSteps, DecrementOutOfRange> {
    if !excl_end {
        return Ok(if from > to {
            StringSteps::empty()
        } else {
            StringSteps::new(to, from, excl_start)
        });
    }
    if from == to {
        return Ok(StringSteps::empty());
    }
    let last = string_pred_checked(to).ok_or(DecrementOutOfRange)?;
    Ok(if from > last.as_str() {
        StringSteps::empty()
    } else {
        StringSteps::new(&last, from, excl_start)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn joined(steps: StringSteps) -> String {
        steps
            .map(|s| s.unwrap_or_else(|_| "!".to_string()))
            .collect::<Vec<_>>()
            .join(" ")
    }

    #[test]
    fn a_range_follows_string_order() {
        for (from, to, expected) in [
            ("1", "10", "1"),
            ("8", "11", ""),
            ("10", "9", "10"),
            ("10", "12", "10 11 12"),
            ("a", "e", "a b c d e"),
            ("a", "ba", "a b"),
            ("ab", "ba", "ab aa bb ba"),
            ("ab", "x", "ab"),
        ] {
            assert_eq!(joined(string_range(from, to, false, false)), expected);
        }
        assert_eq!(joined(string_range("1", "10", true, false)), "2");
        assert_eq!(joined(string_range("a", "d", true, true)), "b c");
        assert_eq!(joined(string_range("a", "a", true, true)), "");
        assert_eq!(joined(string_range("aa", "ab", false, true)), "aa ab");
    }

    #[test]
    fn a_reversed_range_walks_from_the_end() {
        let reversed = |from, to, excl_start, excl_end| {
            string_range_reversed(from, to, excl_start, excl_end)
                .map(joined)
                .unwrap_or_else(|_| "!".to_string())
        };
        assert_eq!(reversed("1", "10", false, false), "10");
        assert_eq!(reversed("a", "d", true, true), "c b");
        assert_eq!(reversed("x", "ab", false, false), "");
        assert_eq!(reversed("a", "aa", false, false), "aa !");
        assert_eq!(reversed("z", "a", false, true), "!");
    }
}
