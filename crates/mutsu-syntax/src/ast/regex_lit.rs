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
use crate::symbol::Symbol;
use std::sync::Arc;

/// Source-level adverb spellings retained on a regex literal, for its
/// `.gist`/`.raku` after the execution pattern has been normalized with
/// inline modifiers.
pub type RegexSourceAdverbs = Arc<Vec<(String, Option<String>)>>;

/// A regex literal: its execution pattern and what kind of regex it is.
/// One shared handle, so a tree node holding it stays small and clones
/// cheaply.
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
#[serde(transparent)]
pub struct RegexLit(Arc<RegexLitData>);

/// The contents of a [`RegexLit`].
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct RegexLitData {
    /// The pattern execution reads (inline adverb prefixes included).
    pub pattern: Arc<String>,
    /// The parser's structural tree of the pattern, when it built one.
    pub source_tree: Option<Arc<RegexTree>>,
    /// The verbatim declaration text of a grammar `token`/`rule`/`regex` or
    /// an anonymous declarator term (`Regex.gist`).
    pub declared_source: Option<Arc<str>>,
    /// The name a declarator term was written with (`anon token x { }`).
    #[serde(default)]
    pub name: Option<Symbol>,
    pub kind: RegexLitKind,
}

/// What a [`RegexLit`] stands for.
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub enum RegexLitKind {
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
pub struct RegexLitAdverbs {
    pub global: bool,
    pub exhaustive: bool,
    pub overlap: bool,
    pub pos: bool,
    /// The literal argument of `:pos(N)`; `None` anchors at the previous
    /// match's end.
    pub pos_value: Option<usize>,
    pub continue_: bool,
    /// The literal argument of `:continue(N)`; `None` starts at the previous
    /// match's end.
    pub continue_value: Option<usize>,
    pub ignore_case: bool,
    pub sigspace: bool,
    pub samecase: bool,
    pub samespace: bool,
    pub source_adverbs: Option<RegexSourceAdverbs>,
    /// The pattern as written, for `.gist`/`.raku`, when `pattern` no longer
    /// spells it (a nested `BEGIN` lifted out of it, #20868).
    pub display_pattern: Option<Arc<str>>,
}

impl RegexLit {
    /// A plain regex over `pattern`.
    // Cost: O(1) (one allocation; the pattern is moved).
    pub fn plain(pattern: String) -> Self {
        RegexLit(Arc::new(RegexLitData {
            pattern: Arc::new(pattern),
            source_tree: None,
            declared_source: None,
            name: None,
            kind: RegexLitKind::Plain,
        }))
    }

    /// A regex over `pattern` written with `adverbs`.
    // Cost: O(1).
    pub fn adverbed(pattern: String, adverbs: RegexLitAdverbs) -> Self {
        RegexLit(Arc::new(RegexLitData {
            pattern: Arc::new(pattern),
            source_tree: None,
            declared_source: None,
            name: None,
            kind: RegexLitKind::Adverbs(Box::new(adverbs)),
        }))
    }

    /// An anonymous declarator term's regex, with its declared signature.
    // Cost: O(1).
    pub fn anon_code(pattern: String, signature: Option<Vec<ParamDef>>) -> Self {
        RegexLit(Arc::new(RegexLitData {
            pattern: Arc::new(pattern),
            source_tree: None,
            declared_source: None,
            name: None,
            kind: RegexLitKind::Code {
                signature: signature.map(Arc::new),
            },
        }))
    }

    /// This literal with `tree` as its source tree.
    // Cost: O(1) plus the clone of the adverbs, if any.
    pub fn with_source_tree(&self, tree: RegexTree) -> Self {
        RegexLit(Arc::new(RegexLitData {
            pattern: Arc::clone(&self.0.pattern),
            source_tree: Some(Arc::new(tree)),
            declared_source: self.0.declared_source.clone(),
            name: self.0.name,
            kind: self.0.kind.clone(),
        }))
    }

    /// This literal with `source` as its declaration text.
    // Cost: O(|source|).
    pub fn with_declared_source(mut self, source: &str) -> Self {
        Arc::make_mut(&mut self.0).declared_source = Some(Arc::from(source));
        self
    }

    /// This literal as the regex of a declaration with the parameters
    /// `params`.
    // Cost: O(p), p = the parameters.
    pub fn with_params(mut self, params: &[ParamDef]) -> Self {
        Arc::make_mut(&mut self.0).kind = RegexLitKind::Code {
            signature: (!params.is_empty()).then(|| Arc::new(params.to_vec())),
        };
        self
    }

    /// This literal with `pattern` as its execution pattern.
    // Cost: O(1).
    pub fn with_pattern(mut self, pattern: String) -> Self {
        Arc::make_mut(&mut self.0).pattern = Arc::new(pattern);
        self
    }

    /// This literal with the name it was declared by (`Regex.name`).
    // Cost: O(1).
    pub fn with_name(mut self, name: Symbol) -> Self {
        Arc::make_mut(&mut self.0).name = Some(name);
        self
    }

    /// The name of a declarator term.
    // Cost: O(1).
    pub fn name(&self) -> Option<Symbol> {
        self.0.name
    }

    /// The declaration text, for a declared or declarator-term regex.
    // Cost: O(1).
    pub fn declared_source(&self) -> Option<&str> {
        self.0.declared_source.as_deref()
    }

    /// The execution pattern.
    // Cost: O(1).
    pub fn pattern(&self) -> &str {
        &self.0.pattern
    }

    /// The execution pattern, as a shared handle.
    // Cost: O(1).
    pub fn pattern_arc(&self) -> &Arc<String> {
        &self.0.pattern
    }

    /// The source tree as a shared handle.
    // Cost: O(1).
    pub fn source_tree_arc(&self) -> Option<&Arc<RegexTree>> {
        self.0.source_tree.as_ref()
    }

    /// The declaration text as a shared handle.
    // Cost: O(1).
    pub fn declared_source_arc(&self) -> Option<&Arc<str>> {
        self.0.declared_source.as_ref()
    }

    /// What kind of regex this is.
    // Cost: O(1).
    pub fn kind(&self) -> &RegexLitKind {
        &self.0.kind
    }

    /// The source tree, when the parser built one.
    // Cost: O(1).
    pub fn source_tree(&self) -> Option<&RegexTree> {
        self.0.source_tree.as_deref()
    }

    /// The adverbs, for a literal written with them.
    // Cost: O(1).
    pub fn adverbs(&self) -> Option<&RegexLitAdverbs> {
        match &self.0.kind {
            RegexLitKind::Adverbs(a) => Some(a),
            _ => None,
        }
    }

    /// Whether the run-time value views as a plain `Regex` (no adverbs).
    // Cost: O(1).
    pub fn is_plain(&self) -> bool {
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
