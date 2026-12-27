//! The modes (`:i`, `:m`, `:s`, `:r`) in force at the start of each branch of an
//! alternation or a conjunction. A modifier holds from where it is written to
//! the end of its group, over the `|` and `&` that follow: in
//! `/ a | :i b | c /` the `c` ignores case too, and `a` does not.

use super::parse::regex_parse_core::with_adverbs;
use super::parse::regex_parse_escape::mark_exact_level;
use super::parse::regex_parser::RegexParser;
use super::rule_call_sites::starts_declaration;
use super::rule_call_sites::{skip_angle, skip_code, skip_comment, skip_quoted, skip_to};
use super::types::RegexPattern;

/// The modes in force at one place of a regex.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub struct Modes {
    pub ratchet: bool,
    pub ignore_case: bool,
    pub ignore_mark: bool,
    pub sigspace: bool,
}

/// How the branches of one alternation or conjunction carry their modes. Each
/// is parsed as a pattern of its own, so the adverbs in force around it have to
/// be written in front of it again: `/ :s a b & a b /` would otherwise match
/// its second branch without the whitespace matchers sigspace adds, and
/// `/ :r \w+ & xy /` would let `\w+` backtrack to `xy`.
pub struct MixedModes {
    /// Whether every branch starts under `:i`.
    pub all_ignore_case: bool,
    /// Whether every branch starts under `:m`.
    pub all_ignore_mark: bool,
    /// Whether some branches start under `:m` and others do not.
    marks_mixed: bool,
}

impl MixedModes {
    /// `starts`: the modes at the start of each branch.
    // Cost: O(b), b = branches.
    pub fn of(starts: &[Modes]) -> Self {
        let all_ignore_mark = starts.iter().all(|modes| modes.ignore_mark);
        Self {
            all_ignore_case: starts.iter().all(|modes| modes.ignore_case),
            all_ignore_mark,
            marks_mixed: !all_ignore_mark && starts.iter().any(|modes| modes.ignore_mark),
        }
    }

    /// `branch` behind the adverbs in force at its start.
    // Cost: O(n), n = length of the branch.
    pub fn branch_source(&self, branch: &str, modes: Modes) -> String {
        with_adverbs(
            branch,
            &[
                (modes.ratchet, ":ratchet "),
                (modes.sigspace, ":s "),
                (modes.ignore_mark && self.marks_mixed, ":m "),
                (modes.ignore_case && !branch.starts_with(":i"), ":i "),
            ],
        )
        .into_owned()
    }

    /// The parsed branch `pattern`; one that compares marks next to one that
    /// ignores them says so, or an enclosing `:m` would take them away.
    // Cost: O(1).
    pub fn level(&self, pattern: RegexPattern) -> RegexPattern {
        if self.marks_mixed && !pattern.ignore_mark {
            mark_exact_level(pattern)
        } else {
            pattern
        }
    }
}

/// The modes at the start of each of `branches`, and at the end of the last;
/// `modes` holds at the start of the first.
// Cost: O(n), n = length of the branches.
pub fn along(branches: &[String], mut modes: Modes) -> Vec<Modes> {
    let mut found = Vec::with_capacity(branches.len() + 1);
    found.push(modes);
    for branch in branches {
        follow(branch, &mut modes);
        found.push(modes);
    }
    found
}

/// Whether the regex `text` holds a modifier outside its groups.
// Cost: O(n), n = length of `text`.
pub fn switches(text: &str) -> bool {
    follow(text, &mut Modes::default())
}

/// Applies the modifiers `text` holds outside its groups to `modes`, and
/// answers whether there is one.
// Cost: O(n), n = length of `text`.
fn follow(text: &str, modes: &mut Modes) -> bool {
    if !text.contains(':') {
        return false;
    }
    let chars: Vec<char> = text.chars().collect();
    let mut found = false;
    let mut depth = 0usize;
    let mut i = 0;
    while let Some(&c) = chars.get(i) {
        i = match c {
            '\\' => i + 2,
            '#' => skip_comment(&chars, i),
            '{' => skip_code(&chars, i + 1),
            '$' | '@' | '%' if chars.get(i + 1) == Some(&'(') => skip_to(&chars, i + 2, ')'),
            '<' if chars.get(i + 1) == Some(&'(') => i + 2,
            ')' if chars.get(i + 1) == Some(&'>') => i + 2,
            '<' if chars.get(i + 1) == Some(&'<') => i + 2,
            '<' => skip_angle(&chars, i + 1),
            '(' | '[' => {
                depth += 1;
                i + 1
            }
            ')' | ']' => {
                depth = depth.saturating_sub(1);
                i + 1
            }
            ':' if starts_declaration(&chars[i + 1..]) => skip_to(&chars, i + 1, ';'),
            ':' if depth == 0 => {
                let rest: String = chars[i + 1..].iter().collect();
                match RegexParser::try_parse_inline_modifier(
                    &rest,
                    &mut modes.ratchet,
                    &mut modes.ignore_case,
                    &mut modes.ignore_mark,
                    &mut modes.sigspace,
                ) {
                    Some(after) => {
                        found = true;
                        i + 1 + rest[..rest.len() - after.len()].chars().count()
                    }
                    None => i + 1,
                }
            }
            c => match super::parse::regex_parse::regex_quote_closer(c) {
                Some(closer) => skip_quoted(&chars, i + 1, closer),
                None => i + 1,
            },
        };
    }
    found
}

#[cfg(test)]
mod tests {
    use super::{Modes, along, switches};

    #[test]
    fn a_modifier_holds_for_the_branches_after_it() {
        let branches = ["a ", " :i b ", " [ :!i c ] ", " :i(0) :s d"].map(str::to_string);
        let cases: Vec<_> = along(&branches, Modes::default())
            .iter()
            .map(|modes| (modes.ignore_case, modes.sigspace))
            .collect();
        assert_eq!(
            cases,
            [
                (false, false),
                (false, false),
                (true, false),
                (true, false),
                (false, true)
            ]
        );
    }

    #[test]
    fn text_that_is_no_modifier() {
        for text in [
            "':i'",
            "<[:i]>",
            "{ :i }",
            "( :i a )",
            "<?before :i a>",
            ":my $x = :i;",
            "a: b",
            "\\:i",
            "# :i\n a",
            "$( :i )",
            "<:Letter>",
        ] {
            assert!(!switches(text), "{text}");
        }
        for text in [
            ":i",
            "a :i b",
            "'x' :r",
            "( a ) :s",
            "<( :i a )>",
            "<< :i a",
        ] {
            assert!(switches(text), "{text}");
        }
    }
}
