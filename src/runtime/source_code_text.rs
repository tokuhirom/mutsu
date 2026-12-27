//! A prose-free view of a compilation unit's source text.
//!
//! Several builtin preludes are gated on the source *mentioning* a name --
//! `NativeCall`, `does IO::Socket`, `trait_mod:<does>`, `Metamodel::Naming`
//! (see [`crate::runtime::run_prelude`]). Those gates used to run against the
//! raw source, so a name that appeared only in a **comment** switched the
//! prelude on: `# use NativeCall registers GLOBAL::nativecast` alone made
//! `&nativecast` resolvable in a program that never asked for it, and it
//! silently masked the failure a `t/` pin existed to catch (GH #7611).
//!
//! A comment is not code, and neither is a Pod block. [`CodeText`] is the one
//! place that distinction is made: it holds the source with `#` comments and
//! Pod blocks removed, and it is the only thing the prelude gates can be asked
//! about, so a gate added later cannot go back to reading raw text by mistake.
//!
//! String literals are deliberately left alone. A string *is* code -- a
//! `require ::('NativeCall')` names its module in one -- and recognising every
//! Raku quoting construct (`q//`, `qq{}`, heredocs, `«»`) well enough to blank
//! them out would risk dropping real code from the view. Prose is the part
//! that is definitionally not code, and prose is what this removes.
//!
//! Every judgement call here is biased toward *keeping* text: when a line
//! cannot be resolved with confidence (an unterminated quote, i.e. a
//! multi-line string), the line is kept verbatim. Keeping too much only
//! preserves the previous, over-eager behaviour for that one line; dropping
//! too much would lose a prelude a real program needs.

use std::borrow::Cow;

/// A compilation unit's source with comments and Pod removed.
///
/// Construct it with [`CodeText::from_source`]; the inner text is not exposed
/// as a plain `&str` for gating, only through [`CodeText::contains`], so the
/// prelude gates cannot accidentally be handed raw source.
pub(crate) struct CodeText<'a>(Cow<'a, str>);

impl<'a> CodeText<'a> {
    /// Strip `#` comments and Pod blocks from `source`.
    pub(crate) fn from_source(source: &'a str) -> Self {
        if !has_prose_marker(source) {
            return CodeText(Cow::Borrowed(source));
        }
        CodeText(Cow::Owned(strip_prose(source)))
    }

    /// The text view of a unit that has no source text (`EVAL($ast)`): the
    /// names its tree uses, spelled the way the prelude gates look for them.
    /// A call or type is its bare name, a `sub` declaration is `sub NAME`, and
    /// any other declaration is `role NAME class NAME` (the tree does not tell
    /// the two apart here, and a gate only asks whether the unit declares the
    /// name itself). A gate that needs a spelling this view cannot give
    /// (a spelling no tree node carries) stays closed for such a unit; the
    /// `trait_mod:<is>` call passing `:default(...)` is spelled for it.
    // Cost: O(n), n = size of the unit's AST.
    pub(crate) fn from_unit(stmts: &[crate::ast::Stmt]) -> CodeText<'static> {
        use crate::ast_visit::{NameKind, Visit, walk_stmt};
        #[derive(Default)]
        struct Names(String);
        impl<'ast> Visit<'ast> for Names {
            // A class's composed roles are spelled the way the source writes
            // them (`does Iterator`), which is what the gates that key on
            // composition ask for (`inject_iterator_role_prelude`): the tree
            // only reports the role as a type name otherwise (#16387).
            fn visit_stmt(&mut self, stmt: &'ast crate::ast::Stmt) {
                if let crate::ast::Stmt::ClassDecl { does_parents, .. } = stmt {
                    use std::fmt::Write;
                    for role in does_parents {
                        let _ = write!(self.0, "does {role} ");
                    }
                }
                // `trait_mod:<is>($attr, :default($v))` as a statement.
                if let crate::ast::Stmt::Call { name, args, .. } = stmt
                    && *name == crate::sym!("trait_mod:<is>")
                    && args.iter().any(|arg| {
                        matches!(arg, crate::ast::CallArg::Named { name, .. } if name == "default")
                    })
                {
                    self.0.push_str(":default( ");
                }
                walk_stmt(self, stmt);
            }

            // The `:default(` spelling the `trait_mod:<is>` default gate asks
            // for: a call to that routine passing a `default` pair.
            fn visit_expr(&mut self, expr: &'ast crate::ast::Expr) {
                // `nqp::getattr($c, Array, '$!descriptor')`: the source gate
                // for the `ContainerDescriptor` prelude asks for this spelling.
                if let crate::ast::Expr::Literal(v) = expr
                    && v.as_str().is_some_and(|s| s.contains("$!descriptor"))
                {
                    self.0.push_str("$!descriptor ");
                }
                if let crate::ast::Expr::Call { name, args, .. } = expr
                    && *name == crate::sym!("trait_mod:<is>")
                    && args.iter().any(|arg| {
                        matches!(arg, crate::ast::Expr::Binary {
                            left, op: crate::token_kind::TokenKind::FatArrow, ..
                        } if matches!(&**left, crate::ast::Expr::Literal(v) if v.as_str() == Some("default")))
                    })
                {
                    self.0.push_str(":default( ");
                }
                crate::ast_visit::walk_expr(self, expr);
            }

            fn visit_name(&mut self, name: &str, kind: NameKind) {
                use std::fmt::Write;
                let _ = match kind {
                    NameKind::SubDecl => write!(self.0, "sub {name} "),
                    // A module the unit loads, spelled as the source writes it:
                    // the gates that skip a prelude the module itself provides
                    // (`use Hash::Ordered`) key on it.
                    NameKind::Module => write!(self.0, "use {name} need {name} "),
                    NameKind::Decl => write!(self.0, "role {name} class {name} "),
                    NameKind::Call
                    | NameKind::UserRoutineCall
                    | NameKind::CodeVar
                    | NameKind::Type
                    | NameKind::Term
                    | NameKind::Trait => write!(self.0, "{name} "),
                    _ => Ok(()),
                };
            }
        }
        let mut names = Names::default();
        for stmt in stmts {
            names.visit_stmt(stmt);
        }
        CodeText(Cow::Owned(names.0))
    }

    /// Whether `text` occurs as a name of its own, not as the end of a longer
    /// one (`Scheduler.new`, but not in `ThreadPoolScheduler.new`).
    // Cost: O(n), n = source bytes.
    pub(crate) fn names(&self, text: &str) -> bool {
        self.0.match_indices(text).any(|(at, _)| {
            !self.0[..at].ends_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '-' | ':'))
        })
    }

    /// Whether the code -- as opposed to the prose around it -- contains
    /// `needle`.
    // Cost: O(n), n = code bytes.
    pub(crate) fn contains(&self, needle: &str) -> bool {
        self.find_from(needle).next().is_some()
    }

    /// The offsets where `needle` starts in the code. A memchr scan for its
    /// first byte with a compare at each hit: the code views asked here are
    /// often a short `EVAL` string, where a substring searcher's setup costs
    /// more than the scan (#22586).
    // Cost: O(n), n = code bytes.
    fn find_from<'n>(&'n self, needle: &'n str) -> impl Iterator<Item = usize> + Clone + 'n {
        let hay = self.0.as_bytes();
        let first = needle.as_bytes().first().copied();
        let fits = hay.len() >= needle.len();
        first
            .filter(|_| fits)
            .into_iter()
            .flat_map(move |b| memchr::memchr_iter(b, hay))
            .filter(move |&at| hay[at..].starts_with(needle.as_bytes()))
    }

    /// Whether the code contains `needle` as a whole name: not followed by an
    /// identifier character, nor by a `:` (a `::` package separator or a
    /// `:ver<>`-style adverb). `class Iterator {` matches `class Iterator`;
    /// `class Iterator::Chunked` and `class IteratorX` do not.
    ///
    /// A space in `needle` stands for any run of whitespace, as the grammar
    /// reads it: `use\tHash::Ordered` and `use\n  Hash::Ordered` match
    /// `use Hash::Ordered` (TOP, #22455).
    // Cost: O(n * k), n = code bytes, k = needle words.
    pub(crate) fn contains_name(&self, needle: &str) -> bool {
        // A match spells every byte of `needle`, a space as at least one
        // whitespace byte: a shorter code view holds none. (The needles are
        // words separated by single spaces.)
        debug_assert!(
            !needle.contains("  ") && needle.trim() == needle,
            "contains_name needle {needle:?} is not single-spaced words"
        );
        if self.0.len() < needle.len() {
            return false;
        }
        let mut words = needle.split(' ').filter(|w| !w.is_empty());
        let Some(first) = words.next() else {
            return false;
        };
        self.find_from(first).any(|at| {
            let mut tail = &self.0[at + first.len()..];
            for word in words.clone() {
                let trimmed = tail.trim_start();
                if trimmed.len() == tail.len() || !trimmed.starts_with(word) {
                    return false;
                }
                tail = &trimmed[word.len()..];
            }
            !tail
                .chars()
                .next()
                .is_some_and(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\'' | ':'))
        })
    }
}

/// Cheap pre-check: a source with no `#` and no line starting with `=` has no
/// comment and no Pod block, so it is its own code view.
fn has_prose_marker(source: &str) -> bool {
    source.as_bytes().contains(&b'#') || source.starts_with('=') || source.contains("\n=")
}

/// The prose-removal pass. Line-oriented: both `#` comments and Pod blocks are
/// line-terminated constructs, and working a line at a time keeps a
/// misjudgement contained to that line.
fn strip_prose(source: &str) -> String {
    let mut out = String::with_capacity(source.len());
    // `Some(name)` while inside `=begin NAME` ... `=end NAME`.
    let mut in_delimited_pod: Option<String> = None;
    // Inside an abbreviated/`=for` Pod block, which runs to the next blank line.
    let mut in_pod_paragraph = false;
    // Everything after `=finish` is the `$=finish` data section, not code at all.
    let (code, _) = crate::parser::unit_layout::split(source);
    for line in code.lines() {
        let trimmed = line.trim_start();
        if let Some(name) = &in_delimited_pod {
            if let Some(rest) = trimmed.strip_prefix("=end")
                && rest.trim() == name.as_str()
            {
                in_delimited_pod = None;
            }
            out.push('\n');
            continue;
        }
        if in_pod_paragraph {
            if trimmed.is_empty() {
                in_pod_paragraph = false;
            }
            out.push('\n');
            continue;
        }
        if is_pod_directive(trimmed) {
            if let Some(rest) = trimmed.strip_prefix("=begin ") {
                // The configuration after the name (`=begin data :key<k>`) is
                // not part of what `=end` repeats.
                let name = rest.split_whitespace().next().unwrap_or_default();
                in_delimited_pod = Some(name.to_string());
            } else if !trimmed.starts_with("=end ") {
                in_pod_paragraph = true;
            }
            out.push('\n');
            continue;
        }
        out.push_str(strip_line_comment(line));
        out.push('\n');
    }
    out
}

/// Whether a (left-trimmed) line opens or continues a Pod block: `=` followed
/// by an identifier character. Raku itself reads a line-initial `=word` as Pod,
/// so this cannot swallow a line that would have parsed as code.
fn is_pod_directive(trimmed: &str) -> bool {
    let mut chars = trimmed.chars();
    chars.next() == Some('=')
        && chars
            .next()
            .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
}

/// Return `line` up to a `#` that starts a comment, or the whole line when it
/// has none.
///
/// The scan tracks single- and double-quoted strings so a `#` inside one is not
/// mistaken for a comment (`say "#"; use NativeCall;` keeps its `use`). If the
/// line ends inside a quote it is part of a multi-line string this
/// line-oriented pass cannot see the end of, so the line is kept whole rather
/// than guessed at.
fn strip_line_comment(line: &str) -> &str {
    #[derive(PartialEq)]
    enum Quote {
        None,
        Single,
        Double,
    }
    let bytes = line.as_bytes();
    let mut quote = Quote::None;
    let mut i = 0;
    while i < bytes.len() {
        let b = bytes[i];
        match quote {
            Quote::None => match b {
                b'#' => return &line[..i],
                b'"' => quote = Quote::Double,
                // `'` is also an identifier character in Raku (`isn't-ok`),
                // but only between two word characters; anywhere else it opens
                // a string.
                b'\'' if !is_identifier_apostrophe(bytes, i) => quote = Quote::Single,
                _ => {}
            },
            Quote::Single => match b {
                b'\\' => i += 1,
                b'\'' => quote = Quote::None,
                _ => {}
            },
            Quote::Double => match b {
                b'\\' => i += 1,
                b'"' => quote = Quote::None,
                _ => {}
            },
        }
        i += 1;
    }
    // Unterminated quote: an in-flight multi-line string. Keep the line.
    line
}

/// Whether the `'` at `i` is the identifier-internal apostrophe Raku allows
/// (`don't`), which requires a word character on both sides.
fn is_identifier_apostrophe(bytes: &[u8], i: usize) -> bool {
    let word = |b: u8| b.is_ascii_alphanumeric() || b == b'_';
    i > 0 && word(bytes[i - 1]) && bytes.get(i + 1).copied().is_some_and(word)
}

#[cfg(test)]
mod tests {
    use super::CodeText;

    fn code(source: &str) -> String {
        // Round-trip through the public constructor so the tests exercise the
        // same path the prelude gates take.
        CodeText::from_source(source).0.into_owned()
    }

    #[test]
    fn contains_finds_every_occurrence_of_the_first_byte() {
        let text = CodeText::from_source("RatRationa Rational");
        assert!(text.contains("Rational"));
        assert!(text.contains("l"));
        assert!(!text.contains("Rationals"));
        assert!(!CodeText::from_source("Ra").contains("Rational"));
        assert!(CodeText::from_source("my $é = Rational").contains_name("Rational"));
        assert!(!CodeText::from_source("RationalX Rational::Y").contains_name("Rational"));
    }

    #[test]
    fn line_comment_is_dropped() {
        assert!(!CodeText::from_source("# use NativeCall\nsay 1;\n").contains("NativeCall"));
        assert!(CodeText::from_source("use NativeCall;\nsay 1;\n").contains("NativeCall"));
    }

    #[test]
    fn trailing_comment_keeps_the_code_before_it() {
        let text = CodeText::from_source("use NativeCall; # NativeCall notes\n");
        assert!(text.contains("use NativeCall;"));
        assert_eq!(code("say 1; # hi\n"), "say 1; \n");
    }

    #[test]
    fn hash_inside_a_string_is_not_a_comment() {
        assert!(CodeText::from_source("say \"#\"; use NativeCall;\n").contains("NativeCall"));
        assert!(CodeText::from_source("say '#'; use NativeCall;\n").contains("NativeCall"));
        assert!(CodeText::from_source("say \"a\\\"#\"; use NativeCall;\n").contains("NativeCall"));
    }

    #[test]
    fn an_apostrophe_in_an_identifier_does_not_open_a_string() {
        // `don't` is one identifier; the `#` after it still starts a comment.
        assert!(!CodeText::from_source("don't-do(); # use NativeCall\n").contains("NativeCall"));
    }

    #[test]
    fn an_unterminated_quote_keeps_the_line() {
        // A multi-line string this line-oriented pass cannot resolve: keep it
        // rather than guess, which is the previous behaviour for that line only.
        assert_eq!(code("say 'a # b\n"), "say 'a # b\n");
    }

    #[test]
    fn delimited_pod_is_dropped() {
        let src = "=begin pod\nuse NativeCall in prose\n=end pod\nsay 1;\n";
        assert!(!CodeText::from_source(src).contains("NativeCall"));
        assert!(CodeText::from_source(src).contains("say 1;"));
    }

    #[test]
    fn code_after_a_pod_block_with_a_configuration_is_kept() {
        let src = "=begin data :key<k>\nprose\n=end data\nuse NativeCall;\n";
        let code = CodeText::from_source(src);
        assert!(!code.contains("prose"));
        assert!(code.contains("use NativeCall"));
    }

    #[test]
    fn abbreviated_pod_runs_to_the_blank_line() {
        let src = "=head1 use NativeCall\nstill NativeCall prose\n\nsay 1;\n";
        assert!(!CodeText::from_source(src).contains("NativeCall"));
        assert!(CodeText::from_source(src).contains("say 1;"));
    }

    #[test]
    fn finish_section_is_not_code() {
        let src = "say 1;\n=finish\nuse NativeCall\n";
        assert!(!CodeText::from_source(src).contains("NativeCall"));
    }

    #[test]
    fn source_without_prose_is_borrowed_unchanged() {
        let src = "use NativeCall;\nsay nativesizeof(int32);\n";
        assert_eq!(code(src), src);
    }

    #[test]
    fn contains_name_matches_whole_names_only() {
        let text =
            CodeText::from_source("class Iterator { }\nclass Iterator::Chunked does Iterator;\n");
        assert!(text.contains_name("class Iterator"));
        assert!(text.contains_name("does Iterator"));
        let nested = CodeText::from_source("class Iterator::Chunked { }\nclass IteratorX { }\n");
        assert!(!nested.contains_name("class Iterator"));
    }

    #[test]
    fn contains_name_reads_any_whitespace_between_words() {
        let text = CodeText::from_source("use\tHash::Ordered;\nrole\n  Foo { }\n");
        assert!(text.contains_name("use Hash::Ordered"));
        assert!(text.contains_name("role Foo"));
        assert!(text.contains_name("Hash::Ordered"));
        assert!(!text.contains_name("use Hash"));
        let glued = CodeText::from_source("useHash::Ordered;\n");
        assert!(!glued.contains_name("use Hash::Ordered"));
    }
}
