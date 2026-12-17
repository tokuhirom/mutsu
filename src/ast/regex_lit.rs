//! A regex literal as the parser writes it (ADR-21905 slice 6b).
//!
//! A regex is a code object at run time: every evaluation of its literal
//! mints a payload with an identity of its own. The parser does not build
//! that object. It records what the host needs to build one: the execution
//! pattern, the adverbs, the source tree, and for a declarator term its
//! signature. The host turns a [`RegexLit`] into its runtime value where the
//! tree is compiled (`value/regex_lit_value.rs`).

use crate::ast::ParamDef;
use crate::regex_tree::RegexTree;
use std::sync::Arc;

/// Source-level adverb spellings retained on a regex literal, for its
/// `.gist`/`.raku` after the execution pattern has been normalized with
/// inline modifiers.
pub(crate) type RegexSourceAdverbs = Arc<Vec<(String, Option<String>)>>;

/// A regex literal: its execution pattern and what kind of regex it is.
/// One shared handle, so a tree node holding it stays small and clones
/// cheaply.
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
#[serde(transparent)]
pub(crate) struct RegexLit(Arc<RegexLitData>);

/// The contents of a [`RegexLit`].
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub(crate) struct RegexLitData {
    /// The pattern execution reads (inline adverb prefixes included).
    pub(crate) pattern: Arc<String>,
    /// The parser's structural tree of the pattern, when it built one.
    pub(crate) source_tree: Option<Arc<RegexTree>>,
    /// The verbatim declaration text of a grammar `token`/`rule`/`regex` or
    /// an anonymous declarator term (`Regex.gist`).
    pub(crate) declared_source: Option<Arc<str>>,
    pub(crate) kind: RegexLitKind,
}

/// What a [`RegexLit`] stands for.
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub(crate) enum RegexLitKind {
    /// `/.../` and `m/.../`: a plain regex.
    Plain,
    /// An anonymous `regex`/`token`/`rule` declarator term, with its declared
    /// signature when it has one.
    Code {
        signature: Option<Arc<Vec<ParamDef>>>,
    },
    /// A literal written with adverbs (`rx:i/.../`, `m:g/.../`).
    Adverbs(Box<RegexLitAdverbs>),
}

/// The adverbs of a [`RegexLitKind::Adverbs`] literal. `:x` and `:nth` are
/// expressions evaluated where the match runs (`Expr::MatchRegexDynamicAdverbs`),
/// so they are not here.
#[derive(Debug, Clone, Default, Hash, serde::Serialize, serde::Deserialize)]
pub(crate) struct RegexLitAdverbs {
    pub(crate) global: bool,
    pub(crate) exhaustive: bool,
    pub(crate) overlap: bool,
    pub(crate) pos: bool,
    /// The literal argument of `:pos(N)`; `None` anchors at the previous
    /// match's end.
    pub(crate) pos_value: Option<usize>,
    pub(crate) continue_: bool,
    /// The literal argument of `:continue(N)`; `None` starts at the previous
    /// match's end.
    pub(crate) continue_value: Option<usize>,
    pub(crate) ignore_case: bool,
    pub(crate) sigspace: bool,
    pub(crate) samecase: bool,
    pub(crate) samespace: bool,
    pub(crate) source_adverbs: Option<RegexSourceAdverbs>,
    /// The pattern as written, for `.gist`/`.raku`, when `pattern` no longer
    /// spells it (a nested `BEGIN` lifted out of it, #20868).
    pub(crate) display_pattern: Option<Arc<str>>,
}

impl RegexLit {
    /// A plain regex over `pattern`.
    // Cost: O(1) (one allocation; the pattern is moved).
    pub(crate) fn plain(pattern: String) -> Self {
        RegexLit(Arc::new(RegexLitData {
            pattern: Arc::new(pattern),
            source_tree: None,
            declared_source: None,
            kind: RegexLitKind::Plain,
        }))
    }

    /// A regex over `pattern` written with `adverbs`.
    // Cost: O(1).
    pub(crate) fn adverbed(pattern: String, adverbs: RegexLitAdverbs) -> Self {
        RegexLit(Arc::new(RegexLitData {
            pattern: Arc::new(pattern),
            source_tree: None,
            declared_source: None,
            kind: RegexLitKind::Adverbs(Box::new(adverbs)),
        }))
    }

    /// An anonymous declarator term's regex, with its declared signature.
    // Cost: O(1).
    pub(crate) fn anon_code(pattern: String, signature: Option<Vec<ParamDef>>) -> Self {
        RegexLit(Arc::new(RegexLitData {
            pattern: Arc::new(pattern),
            source_tree: None,
            declared_source: None,
            kind: RegexLitKind::Code {
                signature: signature.map(Arc::new),
            },
        }))
    }

    /// This literal with `tree` as its source tree.
    // Cost: O(1) plus the clone of the adverbs, if any.
    pub(crate) fn with_source_tree(&self, tree: RegexTree) -> Self {
        RegexLit(Arc::new(RegexLitData {
            pattern: Arc::clone(&self.0.pattern),
            source_tree: Some(Arc::new(tree)),
            declared_source: self.0.declared_source.clone(),
            kind: self.0.kind.clone(),
        }))
    }

    /// This literal with `source` as its declaration text.
    // Cost: O(|source|).
    pub(crate) fn with_declared_source(mut self, source: &str) -> Self {
        Arc::make_mut(&mut self.0).declared_source = Some(Arc::from(source));
        self
    }

    /// The declaration text, for a declared or declarator-term regex.
    // Cost: O(1).
    pub(crate) fn declared_source(&self) -> Option<&str> {
        self.0.declared_source.as_deref()
    }

    /// The execution pattern.
    // Cost: O(1).
    pub(crate) fn pattern(&self) -> &str {
        &self.0.pattern
    }

    /// The execution pattern, as a shared handle.
    // Cost: O(1).
    pub(crate) fn pattern_arc(&self) -> &Arc<String> {
        &self.0.pattern
    }

    /// The source tree as a shared handle.
    // Cost: O(1).
    pub(crate) fn source_tree_arc(&self) -> Option<&Arc<RegexTree>> {
        self.0.source_tree.as_ref()
    }

    /// The declaration text as a shared handle.
    // Cost: O(1).
    pub(crate) fn declared_source_arc(&self) -> Option<&Arc<str>> {
        self.0.declared_source.as_ref()
    }

    /// What kind of regex this is.
    // Cost: O(1).
    pub(crate) fn kind(&self) -> &RegexLitKind {
        &self.0.kind
    }

    /// The source tree, when the parser built one.
    // Cost: O(1).
    pub(crate) fn source_tree(&self) -> Option<&RegexTree> {
        self.0.source_tree.as_deref()
    }

    /// The adverbs, for a literal written with them.
    // Cost: O(1).
    pub(crate) fn adverbs(&self) -> Option<&RegexLitAdverbs> {
        match &self.0.kind {
            RegexLitKind::Adverbs(a) => Some(a),
            _ => None,
        }
    }

    /// Whether the run-time value views as a plain `Regex` (no adverbs).
    // Cost: O(1).
    pub(crate) fn is_plain(&self) -> bool {
        !matches!(self.0.kind, RegexLitKind::Adverbs(_))
    }
}

impl std::hash::Hash for RegexLit {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        let d = &*self.0;
        d.pattern.hash(state);
        d.source_tree.hash(state);
        d.declared_source.hash(state);
        std::mem::discriminant(&d.kind).hash(state);
        if let RegexLitKind::Adverbs(a) = &d.kind {
            a.hash(state);
        }
    }
}
