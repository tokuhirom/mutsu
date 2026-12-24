//! The formatting codes of a Pod paragraph (`B<bold>`, `L<text|url>`), read
//! as rakudo's RakuDoc reader reads them, and their `Doc::Markup` nodes.

use crate::rakuast::Item;
use crate::rakuast::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};

/// A formatting code of a paragraph: `B<bold>`.
pub(super) struct Markup {
    letter: char,
    /// A run of `<` (`<`, `<<`, `<<<`, ...) or a `«`.
    opener: String,
    /// The matching run of `>`, or `»`.
    closer: String,
    atoms: Vec<Atom>,
    /// What follows the first `|` of a code that takes metadata (`L`, `X`, ...).
    meta: Option<Vec<Atom>>,
    /// The pairs of an entity code (`E<gt>`), which has no atoms of its own.
    entities: Option<Vec<(String, String)>>,
}

/// The formatting codes that take metadata after a `|`.
const META_LETTERS: &str = "ADFLMPX";

pub(super) enum Atom {
    Text(String),
    Markup(Markup),
}

/// Why the reader declined a paragraph's text.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Declined {
    /// A code whose closer never comes: its letter and closer, the innermost
    /// such code (rakudo's "RakuDoc markup code B missing endtag '>'").
    Unterminated(String, String),
}

impl Declined {
    /// The error rakudo raises for it.
    // Cost: O(1).
    pub(in crate::rakuast) fn message(&self) -> String {
        match self {
            Declined::Unterminated(letter, closer) => {
                format!("RakuDoc markup code {letter} missing endtag '{closer}'.")
            }
        }
    }
}

/// A code whose closer has not been read yet.
struct Open {
    /// `None` for a balanced run of the opener written without a letter
    /// (`C<a <b> c>`): its text, once it is closed.
    letter: Option<char>,
    opener: String,
    closer: String,
    atoms: Vec<Atom>,
}

/// Append `atom`, a text joined to a text before it.
// Cost: O(n), n = length of the text.
fn push_atom(atoms: &mut Vec<Atom>, atom: Atom) {
    if let (Some(Atom::Text(last)), Atom::Text(text)) = (atoms.last_mut(), &atom) {
        last.push_str(text);
    } else {
        atoms.push(atom);
    }
}

/// The atoms of `text`: rakudo's `Doc::Paragraph.from-string`. A code letter
/// before a `«` or a run of `<` opens a code, wherever it stands (`aB<b>`,
/// #19068); the opener of the innermost open code without a letter must
/// balance; the other angles are text. [`Declined`] for a code that is never
/// closed.
// Cost: O(n * d), n = length of the text, d = depth of the codes.
pub(super) fn parse_atoms(text: &str) -> Result<Vec<Atom>, Declined> {
    let chars: Vec<char> = text.chars().collect();
    let mut done: Vec<Atom> = Vec::new();
    let mut open: Vec<Open> = Vec::new();
    let mut buf = String::new();
    // The open `V` codes: a code inside one is not looked into.
    let mut verbatims = 0usize;
    let run_of = |ch: char, at: usize| chars[at..].iter().take_while(|c| **c == ch).count();
    let mut i = 0;
    while i < chars.len() {
        let ch = chars[i];
        if matches!(ch, '<' | '«') {
            let letter = i
                .checked_sub(1)
                .map(|p| chars[p])
                .filter(|c| c.is_ascii_uppercase());
            let run = if ch == '<' { run_of('<', i) } else { 1 };
            // Rakudo compares with the opener's own length only: a longer run
            // is balanced as a whole.
            let balances = open
                .last()
                .is_some_and(|o| o.opener.starts_with(ch) && run >= o.opener.chars().count());
            if letter.is_some() || balances {
                if letter.is_some() {
                    buf.pop();
                }
                flush(&mut buf, &mut open, &mut done);
                verbatims += usize::from(letter == Some('V'));
                let close = if ch == '<' { ">" } else { "»" };
                open.push(Open {
                    letter,
                    opener: ch.to_string().repeat(run),
                    closer: close.repeat(run),
                    atoms: Vec::new(),
                });
                i += run;
                continue;
            }
        } else if let Some(current) = open.last() {
            let len = current.closer.chars().count();
            if current.closer.starts_with(ch) && run_of(ch, i) >= len {
                flush(&mut buf, &mut open, &mut done);
                if let Some(code) = open.pop() {
                    let is_verbatim = code.letter == Some('V');
                    let atoms = open.last_mut().map_or(&mut done, |o| &mut o.atoms);
                    close_code(code, verbatims == 0, atoms);
                    verbatims -= usize::from(is_verbatim);
                }
                i += len;
                continue;
            }
        }
        buf.push(ch);
        i += 1;
    }
    if let Some(code) = open.pop() {
        // A balanced run has no letter.
        let letter = code.letter.map(String::from).unwrap_or_default();
        return Err(Declined::Unterminated(letter, code.closer));
    }
    flush(&mut buf, &mut open, &mut done);
    Ok(splat_letterless(done))
}

/// Hand the text read so far to the innermost open code (or the paragraph).
// Cost: O(n), n = length of the text.
fn flush(buf: &mut String, open: &mut [Open], done: &mut Vec<Atom>) {
    if !buf.is_empty() {
        let atoms = open.last_mut().map_or(done, |o| &mut o.atoms);
        push_atom(atoms, Atom::Text(std::mem::take(buf)));
    }
}

/// Append the closed `code` to `atoms`, its metadata read (rakudo's
/// `check-meta`) unless it stands in a `V` code or is one.
// Cost: O(n), n = size of the code.
fn close_code(code: Open, check: bool, atoms: &mut Vec<Atom>) {
    let Open {
        letter,
        opener,
        closer,
        atoms: mut inner,
    } = code;
    // Balanced angles stay a code of their own while the codes around them are
    // closed: a `|` between them divides nothing.
    let letter = letter.unwrap_or(LETTERLESS);
    let mut meta = None;
    let mut entities = None;
    if check && (letter == 'E' || META_LETTERS.contains(letter)) {
        meta = split_meta(&mut inner);
    }
    if check && letter == 'E' {
        entities = Some(read_entities(&mut inner, meta.take()));
    }
    atoms.push(Atom::Markup(Markup {
        letter,
        opener,
        closer,
        atoms: inner,
        meta,
        entities,
    }));
}

/// The letter of balanced angles.
const LETTERLESS: char = '\0';

/// Balanced angles are text (rakudo's `splat-letterless`).
// Cost: O(n), n = size of the atoms.
fn splat_letterless(atoms: Vec<Atom>) -> Vec<Atom> {
    let mut out = Vec::with_capacity(atoms.len());
    for atom in atoms {
        match atom {
            Atom::Markup(mut markup) => {
                markup.atoms = splat_letterless(markup.atoms);
                if markup.letter == LETTERLESS {
                    push_atom(&mut out, Atom::Text(markup.opener));
                    for atom in markup.atoms {
                        push_atom(&mut out, atom);
                    }
                    push_atom(&mut out, Atom::Text(markup.closer));
                } else {
                    out.push(Atom::Markup(markup));
                }
            }
            text => push_atom(&mut out, text),
        }
    }
    out
}

/// Cut `atoms` at the first `|` of their own text; what follows is the
/// metadata.
// Cost: O(n), n = size of the atoms.
fn split_meta(atoms: &mut Vec<Atom>) -> Option<Vec<Atom>> {
    let (at, bar) = atoms.iter().enumerate().find_map(|(at, atom)| match atom {
        Atom::Text(text) => Some((at, text.find('|')?)),
        Atom::Markup(_) => None,
    })?;
    let mut meta = atoms.split_off(at);
    if let Some(Atom::Text(text)) = meta.first_mut() {
        let after = text.split_off(bar + 1);
        text.pop();
        let before = std::mem::replace(text, after);
        if !before.is_empty() {
            atoms.push(Atom::Text(before));
        }
    }
    let mut meta = splat_letterless(meta);
    if meta.len() > 1 && matches!(meta.first(), Some(Atom::Text(text)) if text.is_empty()) {
        meta.remove(0);
    }
    Some(meta)
}

/// The entities of an `E` code: those of the list after its `|`, else those
/// of its text, which is then no longer its text. A code that ends in another
/// code names none.
// Cost: O(n), n = size of the code.
fn read_entities(atoms: &mut Vec<Atom>, meta: Option<Vec<Atom>>) -> Vec<(String, String)> {
    if let Some(meta) = meta {
        let list: String = meta
            .iter()
            .map(|atom| match atom {
                Atom::Text(text) => text.clone(),
                Atom::Markup(markup) => super::super::doc_str::text(&markup_node(markup)),
            })
            .collect();
        return crate::rakuast::pod_entities::pairs_after_bar(&list);
    }
    let Some(Atom::Text(list)) = atoms.pop_if(|atom| matches!(atom, Atom::Text(_))) else {
        return Vec::new();
    };
    atoms.clear();
    // A blank item names nothing and stays the code's text.
    for item in list
        .split(';')
        .filter(|item| !item.is_empty() && item.trim().is_empty())
    {
        atoms.push(Atom::Text(item.to_string()));
    }
    crate::rakuast::pod_entities::pairs(&list)
        .into_iter()
        .filter(|(name, _)| name.is_empty() || !name.trim().is_empty())
        .collect()
}

/// The `Doc::Paragraph` of `atoms`.
// Cost: O(size of the atoms).
pub(super) fn paragraph_node(atoms: &[Atom]) -> RakuAstNode {
    let fields = atoms
        .iter()
        .map(|atom| RakuAstField {
            name: None,
            value: RakuAstFieldValue::Node(match atom {
                Atom::Text(text) => Item::str(text.clone()),
                Atom::Markup(markup) => Item::rakuast(Box::new(markup_node(markup))),
            }),
        })
        .collect();
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::DocParagraph,
        fields,
    }
}

/// The items the atoms of a code are in its node.
// Cost: O(size of the atoms).
fn atom_items(atoms: &[Atom]) -> Vec<Item> {
    atoms
        .iter()
        .map(|atom| match atom {
            Atom::Text(text) => Item::str(text.clone()),
            Atom::Markup(inner) => Item::rakuast(Box::new(markup_node(inner))),
        })
        .collect()
}

/// The `Doc::Markup` of a formatting code.
// Cost: O(size of the code).
fn markup_node(markup: &Markup) -> RakuAstNode {
    let field = |name: &'static str, value: Item| RakuAstField {
        name: Some(name),
        value: RakuAstFieldValue::Node(value),
    };
    let atoms = atom_items(&markup.atoms);
    let mut fields = vec![
        field("letter", Item::str(markup.letter.to_string())),
        field("opener", Item::str(markup.opener.to_string())),
        field("closer", Item::str(markup.closer.to_string())),
    ];
    if !atoms.is_empty() {
        fields.push(RakuAstField {
            name: Some("atoms"),
            value: RakuAstFieldValue::List(atoms),
        });
    }
    if let Some(meta) = &markup.meta {
        fields.push(RakuAstField {
            name: Some("meta"),
            value: RakuAstFieldValue::List(atom_items(meta)),
        });
    }
    if let Some(entities) = markup.entities.as_ref().filter(|e| !e.is_empty()) {
        fields.push(RakuAstField {
            name: Some("meta"),
            value: RakuAstFieldValue::List(
                entities
                    .iter()
                    .map(|(key, value)| Item::pair(key.clone(), Item::str(value.clone())))
                    .collect(),
            ),
        });
    }
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::DocMarkup,
        fields,
    }
}
