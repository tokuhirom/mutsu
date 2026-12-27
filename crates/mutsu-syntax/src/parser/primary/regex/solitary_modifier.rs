//! A regex, or a branch of one, that holds nothing but modifiers
//! (`/ :i | foo /`). It would match the empty string: 6.e refuses it, the
//! revisions before it take it as that.

use crate::ast::compile_error::{CompileError, ErrAttr};
use crate::ast::compile_error_typed::solitary_modifier_message;
use crate::parser::parse_result::PError;
use crate::regex_atom_extent::{atom_end, brace_end, lookaround_body_start, lookaround_end};

/// The modifiers that stand alone in one branch, or in a whole level.
struct Solitary {
    /// Where the first of them starts, in characters.
    at: usize,
    modifiers: Vec<String>,
    /// Whether they are one of several branches.
    branch: bool,
}

/// Refuse such a branch in `written`, a regex the rest of the unit, `text`,
/// starts with.
// Cost: O(n), n = length of `written`, when it holds a `:` and the unit is
// 6.e; O(1) for an older revision.
pub(in crate::parser) fn refuse(written: &str, text: &str) -> Result<(), PError> {
    if !written.contains(':') || !crate::parser::current_language_version().starts_with("6.e") {
        return Ok(());
    }
    let blanked = crate::regex_comments::blank_comments(written);
    let chars: Vec<char> = blanked.chars().collect();
    let mut found = Vec::new();
    level(&chars, 0, None, &mut found);
    let place = |at: usize| written.chars().take(at).map(char::len_utf8).sum::<usize>();
    let mut errors: Vec<(CompileError, String, usize)> = found
        .into_iter()
        .map(|one| {
            let at = place(one.at);
            let (error, message) = one.error();
            (error, message, at)
        })
        .collect();
    if errors.len() > 1 {
        let message = errors.iter().map(|(_, message, _)| message.as_str());
        let message = message.collect::<Vec<_>>().join("\n");
        let sorrows = errors
            .into_iter()
            .map(|(error, _, at)| error.ahead_of_end(text.len() - at))
            .collect();
        let group = CompileError::make_comp_group(message.clone(), None, sorrows, Vec::new());
        return Err(PError::fatal_with_exception(message, Box::new(group)));
    }
    match errors.pop() {
        Some((error, message, at)) => Err(PError::fatal_with_exception_at(
            message,
            Box::new(error),
            &text[at..],
        )),
        None => Ok(()),
    }
}

/// [`refuse`] for the `{ ... }` that starts `region` and ends before `rest`, the
/// body of a `token`, `rule` or `regex`.
// Cost: as [`refuse`].
pub(in crate::parser) fn refuse_in_declaration(region: &str, rest: &str) -> Result<(), PError> {
    let end = (region.len() - rest.len()).saturating_sub(1);
    match (region.get(1..end), region.get(1..)) {
        (Some(written), Some(text)) => refuse(written, text),
        _ => Ok(()),
    }
}

impl Solitary {
    // Cost: O(m), m = the modifiers.
    fn error(self) -> (CompileError, String) {
        let text = solitary_modifier_message(
            &self.modifiers.join(" "),
            self.modifiers.len() > 1,
            self.branch,
        );
        let modifiers = self.modifiers.into_iter().map(ErrAttr::str).collect();
        let error = CompileError::make_exception(
            "X::Syntax::Regex::SolitaryModifier",
            &[
                ("message", ErrAttr::str(text.clone())),
                ("modifiers", ErrAttr::array(modifiers)),
                ("branch", ErrAttr::truth(self.branch)),
            ],
        );
        (error, text)
    }
}

/// What one branch holds.
#[derive(Default)]
struct Branch {
    modifiers: Vec<(usize, String)>,
    atoms: bool,
}

/// Reads the level that starts at `start` up to the bracket `close`, or to the
/// end; answers the index after it. What is `found` in the groups of a level
/// comes ahead of what is found in the level.
// Cost: O(n), n = length of the level.
fn level(chars: &[char], start: usize, close: Option<char>, found: &mut Vec<Solitary>) -> usize {
    let mut branches: Vec<Branch> = Vec::new();
    let mut branch = Branch::default();
    let mut i = start;
    while let Some(&c) = chars.get(i) {
        if Some(c) == close {
            i += 1;
            break;
        }
        i = match c {
            c if c.is_whitespace() => i + 1,
            '|' | '&' => {
                branches.push(std::mem::take(&mut branch));
                i + if chars.get(i + 1) == Some(&c) { 2 } else { 1 }
            }
            ':' => {
                if let Some(end) = modifier_end(chars, i) {
                    branch.modifiers.push((i, chars[i..end].iter().collect()));
                    // The `:` of backtrack control.
                    let blanks = chars[end..].iter().take_while(|c| c.is_whitespace());
                    let next = end + blanks.count();
                    let blank = |at: usize| chars.get(at).is_none_or(|c| c.is_whitespace());
                    if chars.get(next) == Some(&':') && blank(next + 1) {
                        next + 1
                    } else {
                        end
                    }
                } else {
                    branch.atoms = true;
                    if starts_word(chars, i + 1) {
                        declaration_end(chars, i)
                    } else {
                        i + 1
                    }
                }
            }
            _ => {
                branch.atoms = true;
                match c {
                    '(' | '[' => {
                        let close = if c == '(' { ')' } else { ']' };
                        level(chars, i + 1, Some(close), found)
                    }
                    '<' if chars.get(i + 1) == Some(&'(') => i + 2,
                    ')' if chars.get(i + 1) == Some(&'>') => i + 2,
                    '<' if chars.get(i + 1) == Some(&'<') => i + 2,
                    '<' => match lookaround_body_start(chars, i)
                        .and_then(|body| Some((body, lookaround_end(chars, body)?)))
                    {
                        Some((body, end)) => {
                            level(&chars[..end], body, None, found);
                            end + 1
                        }
                        None => atom_end(chars, i),
                    },
                    '{' => brace_end(chars, i),
                    _ => atom_end(chars, i),
                }
            }
        };
    }
    branches.push(branch);
    // An operator may open the regex.
    if branches.len() > 1 && branches[0].modifiers.is_empty() && !branches[0].atoms {
        branches.remove(0);
    }
    let several = branches.len() > 1;
    for branch in branches {
        if !branch.atoms
            && let Some(&(at, _)) = branch.modifiers.first()
        {
            found.push(Solitary {
                at,
                modifiers: branch.modifiers.into_iter().map(|(_, text)| text).collect(),
                branch: several,
            });
        }
    }
    i
}

/// Whether a word starts at `at`.
// Cost: O(1).
fn starts_word(chars: &[char], at: usize) -> bool {
    chars
        .get(at)
        .is_some_and(|c| c.is_alphabetic() || *c == '_')
}

/// The index after the modifier whose `:` is at `at`: `:i`, `:!ignorecase`,
/// `:1s`, `:i(0)`, `:dba('name')`. `None` for anything else.
// Cost: O(n), n = length of the modifier.
fn modifier_end(chars: &[char], at: usize) -> Option<usize> {
    let mut start = at + 1;
    let negated = chars.get(start) == Some(&'!');
    let count = |from: usize, of: fn(&char) -> bool| {
        chars[from.min(chars.len())..]
            .iter()
            .take_while(|c| of(c))
            .count()
    };
    start += usize::from(negated);
    if !negated {
        start += count(start, char::is_ascii_digit);
    }
    let end = start + count(start, |c| c.is_alphanumeric() || matches!(c, '_' | '-'));
    let name: String = chars[start..end].iter().collect();
    let argument = chars.get(end) == Some(&'(') && !negated;
    match name.as_str() {
        "i" | "ignorecase" | "m" | "ignoremark" | "s" | "sigspace" | "r" | "ratchet" => {
            let digits = count(end + 1, char::is_ascii_digit);
            let close = end + 1 + digits;
            let taken = argument && digits > 0 && chars.get(close) == Some(&')');
            Some(if taken { close + 1 } else { end })
        }
        "dba" if argument => Some(atom_end(chars, end)),
        _ => None,
    }
}

/// The index after the `;` of the declaration (`:my $x = 1;`) at `at`.
// Cost: O(n), n = length of the declaration.
fn declaration_end(chars: &[char], at: usize) -> usize {
    let mut i = at + 1;
    while let Some(&c) = chars.get(i) {
        i = match c {
            ';' => return i + 1,
            '{' => brace_end(chars, i),
            '(' | '[' | '\'' | '"' | '\\' => atom_end(chars, i),
            _ => i + 1,
        };
    }
    i
}

#[cfg(test)]
mod tests {
    use super::level;

    fn shown(regex: &str) -> String {
        let chars: Vec<char> = regex.chars().collect();
        let mut found = Vec::new();
        level(&chars, 0, None, &mut found);
        let one = |s: &super::Solitary| {
            format!(
                "{}@{}{}",
                s.modifiers.join(" "),
                s.at,
                ["", "|"][usize::from(s.branch)]
            )
        };
        found.iter().map(one).collect::<Vec<_>>().join(", ")
    }

    #[test]
    fn finds_levels_and_branches_of_modifiers() {
        for (regex, expected) in [
            (" :i | foo ", ":i@1|"),
            (" foo && :i(0) :s ", ":i(0) :s@8|"),
            (" :i ", ":i@1"),
            (" [ :!i ] foo", ":!i@3"),
            (" <?before :i | a > ", ":i@10|"),
            (" :dba('a b') | x ", ":dba('a b')@1|"),
            (" | :i ", ":i@3"),
            (" :i: | x ", ":i@1|"),
            (" :i | x | :s ", ":i@1|, :s@10|"),
            (" :i foo | bar ", ""),
            (" :my $x = 1; | foo ", ""),
            (" :i { } | foo ", ""),
            (" ':i' | <[:i]> ", ""),
            (" | foo ", ""),
        ] {
            assert_eq!(shown(regex), expected, "{regex}");
        }
    }
}
