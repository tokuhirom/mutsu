//! `textDocument/references` (ADR-0065 S5b, as amended for #7547).
//!
//! The occurrences come from the RakuAST tree `mutsu_syntax::parse` builds
//! with its lookups resolved, not from spans added to the executing AST
//! (the original D6 plan). Every node the parser read carries its source
//! range, and a range the parser could not pin exactly is absent rather than
//! guessed (ADR-10723's term origins), so a backtracked alternative never
//! shows up as a phantom reference.
//!
//! What counts as "the same thing" depends on what is under the caret:
//!
//! - **A variable** (a use, its `my`/`our`/`state` declaration, or a
//!   parameter): every `Var::Lexical` whose resolution is that very
//!   declaration node. Two variables of one name in different scopes are
//!   kept apart, and a mention inside a string or a comment is not a
//!   reference.
//! - **A routine name** (a call or a `sub` declaration): every call and `sub`
//!   declaration of that name in the document. mutsu resolves a call to a
//!   unit-declared sub by name, not to one declaration node, so this is
//!   name-based (D5: the server does not claim more precision than it has).
//!
//! Anything else (a method name, a type, a dynamic variable) answers no
//! references.

use lsp_types::{Location, Position, Range, Uri};
use mutsu_syntax::{RakuAstClass as C, RakuAstNode};

/// What the caret is on.
enum Target {
    /// A lexical variable, identified by its declaration node.
    Variable(*const RakuAstNode),
    /// A routine, identified by its name.
    Routine(String),
}

/// The references to what sits at `position` in `text`, as ranges.
/// `include_declaration` adds the declaration's own name.
// Cost: O(n), n = length of `text` (one parse and two walks of its tree).
pub fn references_in(text: &str, position: Position, include_declaration: bool) -> Vec<Range> {
    let Some(caret) = char_offset(text, position) else {
        return Vec::new();
    };
    let options = mutsu_syntax::ParseOptions::default().with_resolve_lookups(true);
    let parsed = mutsu_syntax::parse(text, &options);
    let Some(tree) = parsed.tree() else {
        return Vec::new();
    };
    let chars: Vec<char> = text.chars().collect();
    let Some(target) = target_at(tree, &chars, caret) else {
        return Vec::new();
    };
    let mut found: Vec<(usize, usize)> = Vec::new();
    mutsu_syntax::walk(tree, &mut |node, _| {
        if let Some(range) = occurrence(node, &chars, &target, include_declaration) {
            found.push(range);
        }
    });
    found.sort_unstable();
    found.dedup();
    found
        .into_iter()
        .map(|(from, to)| Range {
            start: position_of(&chars, from),
            end: position_of(&chars, to),
        })
        .collect()
}

/// [`references_in`] as locations in the document `uri`.
// Cost: as [`references_in`].
pub fn locations_in(
    uri: &Uri,
    text: &str,
    position: Position,
    include_declaration: bool,
) -> Vec<Location> {
    references_in(text, position, include_declaration)
        .into_iter()
        .map(|range| Location {
            uri: uri.clone(),
            range,
        })
        .collect()
}

/// The innermost name under `caret` and what it refers to.
// Cost: O(n), n = nodes of the tree.
fn target_at(tree: &RakuAstNode, chars: &[char], caret: usize) -> Option<Target> {
    let mut best: Option<((usize, usize), Target)> = None;
    mutsu_syntax::walk(tree, &mut |node, _| {
        let Some((range, target)) = name_of(node, chars) else {
            return;
        };
        // The caret may sit just after the name (an editor's caret at `$x|`).
        if !(range.0 <= caret && caret <= range.1) {
            return;
        }
        let narrower = best
            .as_ref()
            .is_none_or(|(held, _)| range.1 - range.0 < held.1 - held.0);
        if narrower {
            best = Some((range, target));
        }
    });
    best.map(|(_, target)| target)
}

/// The name range `node` spells and what it refers to, for the node kinds
/// [`references_in`] answers for.
// Cost: O(k), k = length of the node's source range.
fn name_of(node: &RakuAstNode, chars: &[char]) -> Option<((usize, usize), Target)> {
    match node.class {
        C::VarLexical => {
            let range = node.source_range()?;
            let declaration = node.resolution()?;
            is_variable_declaration(declaration)
                .then_some((range, Target::Variable(declaration as *const _)))
        }
        C::VarDeclarationSimple | C::ParameterTargetVar => {
            let range = variable_name_range(node, chars)?;
            Some((range, Target::Variable(node as *const _)))
        }
        C::CallName | C::CallNameWithoutParentheses | C::Sub => {
            let range = routine_name_range(node)?;
            let name: String = chars.get(range.0..range.1)?.iter().collect();
            Some((range, Target::Routine(name)))
        }
        _ => None,
    }
}

/// Whether `node` is a declaration a variable reference can name.
// Cost: O(1).
fn is_variable_declaration(node: &RakuAstNode) -> bool {
    matches!(node.class, C::VarDeclarationSimple | C::ParameterTargetVar)
}

/// The range of `node` that is an occurrence of `target`, if it is one.
// Cost: O(k), k = length of the node's source range.
fn occurrence(
    node: &RakuAstNode,
    chars: &[char],
    target: &Target,
    include_declaration: bool,
) -> Option<(usize, usize)> {
    match (target, node.class) {
        (Target::Variable(declaration), C::VarLexical) => {
            let resolved = node.resolution()?;
            std::ptr::eq(resolved, *declaration).then_some(())?;
            node.source_range()
        }
        (Target::Variable(declaration), C::VarDeclarationSimple | C::ParameterTargetVar) => {
            (include_declaration && std::ptr::eq(node, *declaration)).then_some(())?;
            variable_name_range(node, chars)
        }
        (Target::Routine(name), C::CallName | C::CallNameWithoutParentheses | C::Sub) => {
            if node.class == C::Sub && !include_declaration {
                return None;
            }
            let range = routine_name_range(node)?;
            let spelled: String = chars.get(range.0..range.1)?.iter().collect();
            (spelled == *name).then_some(range)
        }
        _ => None,
    }
}

/// The range of the variable name a declaration spells: the first sigilled
/// name in its source range (`$x` of `my Int $x = 1`; a parameter's range is
/// its name already).
// Cost: O(k), k = length of the node's source range.
fn variable_name_range(node: &RakuAstNode, chars: &[char]) -> Option<(usize, usize)> {
    let (from, to) = node.source_range()?;
    let to = to.min(chars.len());
    let mut at = from;
    while at < to {
        if matches!(chars[at], '$' | '@' | '%' | '&') {
            let mut end = at + 1;
            // A twigil (`$!x`, `$*x`, `$.x`) belongs to the name.
            if end < to && matches!(chars[end], '!' | '*' | '.' | '^' | '?' | ':' | '=' | '~') {
                end += 1;
            }
            let name_start = end;
            while end < to && is_name_char(chars, end, to) {
                end += 1;
            }
            if end > name_start {
                return Some((at, end));
            }
        }
        at += 1;
    }
    None
}

/// Whether the character at `at` continues a Raku identifier. A hyphen or an
/// apostrophe does only between alphanumerics (`is-prime`, `don't`).
// Cost: O(1).
fn is_name_char(chars: &[char], at: usize, to: usize) -> bool {
    let c = chars[at];
    if c.is_alphanumeric() || c == '_' {
        return true;
    }
    (c == '-' || c == '\'')
        && at + 1 < to
        && chars[at + 1].is_alphabetic()
        && at > 0
        && chars[at - 1].is_alphanumeric()
}

/// The range of the routine name of a call or a `sub` declaration: its
/// `Name` child.
// Cost: O(f), f = fields of `node`.
fn routine_name_range(node: &RakuAstNode) -> Option<(usize, usize)> {
    node.fields.iter().find_map(|field| match &field.value {
        mutsu_syntax::RakuAstFieldValue::Node(item) => {
            let child = item.node_of()?;
            (child.class == C::Name)
                .then(|| child.source_range())
                .flatten()
        }
        _ => None,
    })
}

/// The character offset of the LSP `position` (UTF-16 units) in `text`.
// Cost: O(n), n = length of `text` up to the position.
fn char_offset(text: &str, position: Position) -> Option<usize> {
    let mut offset = 0usize;
    for (index, line) in text.split('\n').enumerate() {
        if index as u32 == position.line {
            let mut units = 0u32;
            for c in line.chars() {
                if units >= position.character {
                    return Some(offset);
                }
                units += c.len_utf16() as u32;
                offset += 1;
            }
            return Some(offset);
        }
        offset += line.chars().count() + 1;
    }
    None
}

/// The LSP position (UTF-16 units) of the character offset `at`.
// Cost: O(at).
fn position_of(chars: &[char], at: usize) -> Position {
    let mut line = 0u32;
    let mut character = 0u32;
    for &c in chars.iter().take(at) {
        if c == '\n' {
            line += 1;
            character = 0;
        } else {
            character += c.len_utf16() as u32;
        }
    }
    Position { line, character }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn at(line: u32, character: u32) -> Position {
        Position { line, character }
    }

    /// The text each range covers, as `line:col text`.
    fn spelled(text: &str, ranges: &[Range]) -> Vec<String> {
        let lines: Vec<&str> = text.split('\n').collect();
        ranges
            .iter()
            .map(|r| {
                assert_eq!(r.start.line, r.end.line);
                let line: Vec<u16> = lines[r.start.line as usize].encode_utf16().collect();
                let s =
                    String::from_utf16(&line[r.start.character as usize..r.end.character as usize])
                        .unwrap();
                format!("{}:{} {s}", r.start.line, r.start.character)
            })
            .collect()
    }

    fn refs(text: &str, position: Position, decl: bool) -> Vec<String> {
        crate::on_analysis_stack({
            let text = text.to_string();
            move || {
                let ranges = references_in(&text, position, decl);
                spelled(&text, &ranges)
            }
        })
    }

    const SRC: &str =
        "my $x = 1;\nsay $x + foo($x); # $x in a comment\nsub foo($y) { my $x = $y; \"$x\"; $x }\n";

    #[test]
    fn a_variable_use_finds_the_uses_of_its_declaration_only() {
        assert_eq!(refs(SRC, at(1, 5), false), ["1:4 $x", "1:13 $x"]);
        assert_eq!(refs(SRC, at(1, 5), true), ["0:3 $x", "1:4 $x", "1:13 $x"]);
    }

    #[test]
    fn the_declaration_finds_its_uses_and_a_shadowing_one_its_own() {
        assert_eq!(refs(SRC, at(0, 4), true), ["0:3 $x", "1:4 $x", "1:13 $x"]);
        // The inner `my $x`: its uses in the sub body (the one interpolated
        // in a string included), not the outer ones.
        assert_eq!(
            refs(SRC, at(2, 18), true),
            ["2:17 $x", "2:27 $x", "2:32 $x"]
        );
    }

    #[test]
    fn a_parameter_finds_its_uses() {
        assert_eq!(refs(SRC, at(2, 9), true), ["2:8 $y", "2:22 $y"]);
    }

    #[test]
    fn a_routine_name_finds_its_calls_and_declaration() {
        assert_eq!(refs(SRC, at(1, 10), true), ["1:9 foo", "2:4 foo"]);
        assert_eq!(refs(SRC, at(2, 5), false), ["1:9 foo"]);
    }

    #[test]
    fn nothing_under_the_caret_answers_nothing() {
        assert!(refs(SRC, at(0, 8), true).is_empty());
        assert!(refs(SRC, at(9, 0), true).is_empty());
    }

    #[test]
    fn ranges_count_utf16_units() {
        let text = "my $ä = 1;\nsay \"😀\", $ä;\n";
        assert_eq!(refs(text, at(1, 11), true), ["0:3 $ä", "1:10 $ä"]);
    }
}
