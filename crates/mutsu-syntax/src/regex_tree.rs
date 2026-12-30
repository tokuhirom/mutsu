//! The source-level regex tree shared by the parser, RakuAST, and execution
//! lowering (ADR-0088).
//!
//! This is deliberately smaller than the runtime matcher plan.  It records
//! source constructs that must remain visible to RakuAST, while unsupported
//! dynamic constructs stay on the existing string-based execution path until
//! their own tree nodes are implemented.

pub(crate) mod boundary;
mod char_class;
mod enumeration;
mod extension;
mod parse_atoms;
mod parse_captures;
mod parse_lookaround;
mod parse_quotes;
mod quantifier;
mod symbolic;
mod user_code;

pub use char_class::{BackslashClass, CharClassAtom};
pub use enumeration::{CharClassElement, EnumerationElement, PropertyPredicate, is_class_name};
pub use extension::{RegexCode, RegexExtension};
pub use quantifier::{QuantifierKind, RegexBacktrack, RegexQuantifier, RegexSeparator};

/// What [`RegexTree::parse_in_unit`] found. Offsets are in bytes of the source.
pub struct UnitRegex {
    pub tree: Option<RegexTree>,
    /// The first code block that does not parse: where its error is, and the
    /// error.
    pub code_error: Option<(usize, crate::ast::parse_failure::ParseFailure)>,
    /// The spaces between two literal characters that match nothing.
    pub spaces: Vec<usize>,
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct RegexTree {
    pub body: RegexNode,
    #[serde(default)]
    pub match_immediately: bool,
    #[serde(default)]
    pub adverbs: Vec<RegexAdverb>,
    /// The declaration policy that produced this tree, when it came from a
    /// `regex`, `token`, or `rule` declaration. Execution-only prefixes such
    /// as `:ratchet` remain outside the source tree and are applied by the
    /// execution lowerer.
    #[serde(default)]
    pub declaration_kind: Option<RegexDeclKind>,
    /// The name of that declaration as written, when its own name spells it
    /// differently (`x:sym«a»` for `x:sym<a>`); else empty. No `Option`:
    /// `Expr` holds this struct inline and must not grow for it.
    #[serde(default = "no_written_name")]
    pub name_written: crate::symbol::Symbol,
}

/// What [`RegexTree::name_written`] holds when the name is written as it is.
// Cost: O(1).
pub fn no_written_name() -> crate::symbol::Symbol {
    crate::symbol::Symbol::intern("")
}

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, Default, serde::Serialize, serde::Deserialize,
)]
pub enum RegexDeclKind {
    #[default]
    Token,
    Rule,
    Regex,
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct RegexAdverb {
    pub name: String,
    pub argument: Option<String>,
}

fn default_regex_value_sigil() -> char {
    '$'
}

fn default_subrule_alias_capturing() -> bool {
    true
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct SubruleArgs {
    pub args: Vec<crate::ast::Expr>,
    #[serde(default)]
    pub source: Option<String>,
    /// `Expr::Index` deliberately does not retain whether an associative
    /// subscript used braces or angle brackets. Regex subrule arguments need
    /// that source distinction for RakuAST's LiteralHashIndex model node.
    #[serde(default)]
    pub literal_hash_indices: Vec<bool>,
    /// Colonpair values and bareword fat-arrow pairs share the same internal
    /// expression shape. Regex subrule arguments need this source distinction
    /// for RakuAST's ColonPair::Value model node.
    #[serde(default)]
    pub colonpair_values: Vec<bool>,
    /// Variable colonpairs and ordinary named pairs share the same internal
    /// expression shape. Regex subrule arguments need this source distinction
    /// for RakuAST's ColonPair::Variable model node.
    #[serde(default)]
    pub colonpair_variables: Vec<bool>,
    /// Bare true colonpairs and ordinary named pairs share the same internal
    /// expression shape. Regex subrule arguments need this source distinction
    /// for RakuAST's ColonPair::True model node.
    #[serde(default)]
    pub colonpair_trues: Vec<bool>,
    /// Bare false colonpairs and ordinary named pairs share the same internal
    /// expression shape. Regex subrule arguments need this source distinction
    /// for RakuAST's ColonPair::False model node.
    #[serde(default)]
    pub colonpair_falses: Vec<bool>,
}

impl SubruleArgs {
    /// The text of a `:sym<text>` adverb when these arguments are exactly that
    /// adverb (`<value:sym<number>>` keeps it as the one argument `sym<number>`).
    // Cost: O(k), k = length of the adverb text.
    pub fn sym_adverb(&self) -> Option<String> {
        use crate::ast::{Expr, IndexSpelling};
        let [
            Expr::Index {
                target,
                index,
                is_positional: false,
                spelling: IndexSpelling::Angle,
            },
        ] = self.args.as_slice()
        else {
            return None;
        };
        if !matches!(target.as_ref(), Expr::BareWord(key) if key == "sym") {
            return None;
        }
        let (Expr::Literal(text) | Expr::LiteralSrc(text, _)) = index.as_ref() else {
            return None;
        };
        let crate::ast::LitView::Str(text) = text.view() else {
            return None;
        };
        let text = text.to_string();
        let plain = [
            &self.literal_hash_indices,
            &self.colonpair_values,
            &self.colonpair_variables,
            &self.colonpair_trues,
            &self.colonpair_falses,
        ]
        .iter()
        .all(|flags| flags.iter().all(|&flag| !flag));
        (plain && self.source.as_deref() == Some(format!("sym<{text}>").as_str())).then_some(text)
    }
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum RegexNode {
    Literal(String),
    Quote(String),
    Sequence(Vec<RegexNode>),
    Alternation(Vec<RegexNode>),
    SequentialAlternation(Vec<RegexNode>),
    Group(Box<RegexNode>),
    CapturingGroup(Box<RegexNode>),
    NamedCapture {
        name: String,
        #[serde(default)]
        array: bool,
        #[serde(default)]
        hash: bool,
        regex: Box<RegexNode>,
    },
    Subrule {
        name: String,
        capturing: bool,
        /// `None` is an argument-less subrule; `Some` retains an explicit
        /// argument list, including an empty `()`/`:` list. The runtime
        /// matcher still receives the source spelling and evaluates these
        /// expressions at match time. Box the metadata so the structural
        /// regex tree remains small enough for deeply recursive source
        /// parsing.
        #[serde(default)]
        args: Option<Box<SubruleArgs>>,
    },
    SubruleAlias {
        alias: String,
        name: String,
        /// Whether the aliased subrule keeps its own named capture. The
        /// default preserves the historical `<alias=subrule>` shape; a
        /// dot-prefixed target (`<alias=.subrule>`) suppresses it.
        #[serde(default = "default_subrule_alias_capturing")]
        capturing: bool,
        /// `None` is an argument-less alias; `Some` retains an explicit call
        /// boundary, including an empty argument list.
        #[serde(default)]
        args: Option<Box<SubruleArgs>>,
    },
    Lookaround {
        assertion: Box<RegexNode>,
        negated: bool,
        is_behind: bool,
    },
    NamedLookaround {
        assertion: Box<RegexNode>,
        is_behind: bool,
        capturing: bool,
    },
    Interpolation {
        name: String,
        sequential: bool,
    },
    /// `<$name>`, `<@name>`, or `<%name>` — interpolate the current lexical
    /// value as an indirect subrule. The runtime parser resolves the value
    /// when the regex is matched, so this node is retained for RakuAST but
    /// deliberately stays off the static execution-plan path.
    RegexValueInterpolation {
        name: String,
        sequential: bool,
        /// The lexical sigil is observable in RakuAST. These forms share one
        /// model class, but the runtime parser gives each one type-specific
        /// subrule semantics.
        #[serde(default = "default_regex_value_sigil")]
        sigil: char,
    },
    /// `@name` inside a named lookaround's regex argument. It has the same
    /// RakuAST class as scalar interpolation, but array-valued interpolation
    /// must retain the `@` sigil and stay on the runtime parser path.
    ArrayInterpolation {
        name: String,
        sequential: bool,
    },
    /// `<?@name>` / `<!@name>` — a zero-width assertion over the current
    /// elements of an array interpolation. The runtime parser resolves the
    /// array at match time; the source form is retained for RakuAST.
    ArrayLookaround {
        name: String,
        negated: bool,
    },
    /// `<&name>` / `<&name(...)>` — call a lexical routine and interpolate its
    /// return value as a regex. Execution remains on the legacy parser path
    /// while the argument tree and source are retained for RakuAST.
    Callable {
        name: String,
        args: Vec<crate::ast::Expr>,
        /// Preserve the written argument source for the existing runtime
        /// parser. The internal expression tree is not a general-purpose
        /// source printer, so constructed RakuAST nodes fill this from the
        /// representable argument subset.
        #[serde(default)]
        arg_source: Option<String>,
    },
    /// `<::(EXPR)>` / `<.::(EXPR)>` — call the rule whose name `EXPR`
    /// computes when the cursor reaches the call. Execution stays on the
    /// runtime parser path; the expression and its written source are
    /// retained for RakuAST.
    SymbolicSubrule {
        expr: Box<crate::ast::Expr>,
        source: String,
        capturing: bool,
    },
    /// `<?{ ... }>` / `<!{ ... }>` — a zero-width predicate whose body runs
    /// inline in the real interpreter. Keep both the source spelling and the
    /// parsed statements so RakuAST conversion and execution use one tree.
    CodeAssertion {
        code: String,
        negated: bool,
        body: Vec<crate::ast::Stmt>,
    },
    /// `{ ... }` — an inline code block that participates in matching rather
    /// than asserting zero width. Keep the source spelling and parsed body for
    /// the same shared RakuAST/execution boundary as predicate assertions.
    CodeBlock {
        code: String,
        body: Vec<crate::ast::Stmt>,
    },
    /// `<{ ... }>` — evaluate an inline block and match its result as a
    /// regex. This is distinct from a predicate assertion: the block's value
    /// supplies the pattern to match rather than deciding a zero-width test.
    InterpolatedBlock {
        code: String,
        body: Vec<crate::ast::Stmt>,
        sequential: bool,
    },
    Quantified {
        atom: Box<RegexNode>,
        quantifier: RegexQuantifier,
    },
    AnchorBeginningOfString,
    AnchorBeginningOfLine,
    AnchorEndOfString,
    AnchorEndOfLine,
    /// `<<` / `«`
    AnchorLeftWordBoundary,
    /// `>>` / `»`
    AnchorRightWordBoundary,
    /// `<(`: the match starts here.
    MatchFrom,
    /// `<?>`: an assertion that always succeeds, matching nothing.
    AssertionPass,
    /// `<!>`: an assertion that always fails.
    AssertionFail,
    /// `)>`: the match ends here.
    MatchTo,
    CharClass(CharClassAtom),
    /// `<[a..z]>`, `<-alpha>`, `<[ab]-[b]>`
    CharClassAssertion(Vec<CharClassElement>),
    WithWhitespace(Box<RegexNode>),
    /// An internal modifier (`:i`, `:ignorecase`, `:!m`) that switches a
    /// matching mode for the rest of its enclosing group. `long` records the
    /// spelling (`:ignorecase` rather than `:i`), which RakuAST keeps.
    InternalModifier {
        kind: RegexModifierKind,
        long: bool,
        negated: bool,
    },
    /// A construct only the RakuAST boundary reads; see [`RegexExtension`].
    Extension(RegexExtension),
}

/// The matching mode an internal regex modifier switches.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum RegexModifierKind {
    IgnoreCase,
    IgnoreMark,
    Sigspace,
    Ratchet,
}

impl RegexModifierKind {
    /// The short and long adverb spellings (`i` / `ignorecase`).
    // Cost: O(1).
    pub fn spellings(self) -> (&'static str, &'static str) {
        match self {
            Self::IgnoreCase => ("i", "ignorecase"),
            Self::IgnoreMark => ("m", "ignoremark"),
            Self::Sigspace => ("s", "sigspace"),
            Self::Ratchet => ("r", "ratchet"),
        }
    }
}

impl RegexTree {
    /// Parse the supported source subset whose shape is currently needed by
    /// the RakuAST boundary. Returning `None` is intentional: execution
    /// still receives the original pattern, while the converter reports an
    /// honest unsupported boundary for a construct without a source tree.
    pub fn parse_static(source: &str, declaration: bool) -> Option<Self> {
        Self::parse_static_with_options(source, declaration, true, None, false)
    }

    /// [`Self::parse_static`] for a regex whose `source` starts at offset
    /// `unit_base` of the compilation unit being parsed, so the statements of
    /// its code blocks are numbered with the unit's (`use trace`). With
    /// `sigspace` its whitespace matches from the start.
    // Cost: O(n), n = length of `source`, plus the parse of its code blocks.
    pub fn parse_in_unit(
        source: &str,
        declaration: bool,
        sigspace: bool,
        unit_base: Option<usize>,
    ) -> UnitRegex {
        // Array interpolation keeps the existing match-time runtime path, but
        // its source form is still part of the RakuAST regex tree. The
        // execution lowerer deliberately declines these nodes and the value
        // parser reparses them uncached, so retaining them here does not turn
        // dynamic array contents into a static plan.
        let mut parser = Parser::new(source, declaration, true, unit_base, true);
        parser.sigspace = sigspace;
        // The scope of what the pattern declares (`:my \e = 5;`).
        crate::parser::push_pattern_scope();
        let tree = parser.parse_whole();
        crate::parser::pop_pattern_scope();
        UnitRegex {
            tree,
            code_error: parser.code_error,
            spaces: parser
                .spaces
                .iter()
                .map(|&at| parser.chars[..at].iter().map(|c| c.len_utf8()).sum())
                .collect(),
        }
    }

    fn parse_static_with_options(
        source: &str,
        declaration: bool,
        allow_array_interpolation: bool,
        unit_base: Option<usize>,
        in_unit_parse: bool,
    ) -> Option<Self> {
        Parser::new(
            source,
            declaration,
            allow_array_interpolation,
            unit_base,
            in_unit_parse,
        )
        .parse_whole()
    }

    fn parse_lookaround_body(source: &str, in_unit_parse: bool) -> Option<Self> {
        Self::parse_static_with_options(source, false, true, None, in_unit_parse)
    }

    pub fn to_source(&self) -> String {
        let mut source = self.body.to_source();
        // A lone sequential interpolation (`/ ||@list /`) keeps its leading
        // `||` only as that flag; the alternation printers add their own.
        let mut lone = &self.body;
        while let RegexNode::WithWhitespace(inner) = lone {
            lone = inner;
        }
        if matches!(
            lone,
            RegexNode::Interpolation {
                sequential: true,
                ..
            } | RegexNode::ArrayInterpolation {
                sequential: true,
                ..
            }
        ) {
            source.insert_str(0, "||");
        }
        // Whitespace written at the end is significant to a rule (or a `:s`
        // regex), which then matches it after its last atom.
        if ends_with_whitespace(&self.body) {
            source.push(' ');
        }
        source
    }

    /// Return the scalar variables whose values are read by interpolation
    /// nodes. The execution boundary uses this to preserve Regex-valued
    /// interpolation, whose value is itself a regex rather than literal text.
    pub fn interpolation_names(&self) -> Vec<String> {
        let mut names = Vec::new();
        self.body.collect_interpolation_names(&mut names);
        names
    }

    /// Array-valued interpolation is source-representable, but its execution
    /// semantics are owned by the runtime parser, which resolves the current
    /// array elements for each match. Such trees must not enter the static
    /// plan cache, whose key does not include array contents.
    pub fn contains_array_interpolation(&self) -> bool {
        self.body.contains_array_interpolation()
    }

    /// Angle value interpolation reads the referenced value while the runtime
    /// parser builds its execution plan. Such a plan must not enter the
    /// source-tree cache, whose key does not include the current value of the
    /// lexical.
    pub fn contains_regex_value_interpolation(&self) -> bool {
        self.body.contains_regex_value_interpolation()
    }

    /// Anchored patterns with outer lexical interpolation retain the legacy
    /// parser path until the execution plan can resolve the lexical cell
    /// rather than the environment snapshot. This keeps repeated assignments
    /// (for example, interpolation inside a loop) dynamic.
    pub fn contains_anchor(&self) -> bool {
        self.body.contains_anchor()
    }
}

impl RegexNode {
    fn collect_interpolation_names(&self, names: &mut Vec<String>) {
        match self {
            Self::Interpolation { name, .. } => names.push(name.clone()),
            Self::Sequence(nodes)
            | Self::Alternation(nodes)
            | Self::SequentialAlternation(nodes) => {
                for node in nodes {
                    node.collect_interpolation_names(names);
                }
            }
            Self::Quantified { atom, quantifier } => {
                atom.collect_interpolation_names(names);
                if let Some(separator) = &quantifier.separator {
                    separator.node.collect_interpolation_names(names);
                }
            }
            Self::Group(child) | Self::CapturingGroup(child) | Self::WithWhitespace(child) => {
                child.collect_interpolation_names(names)
            }
            Self::NamedCapture { regex, .. } => regex.collect_interpolation_names(names),
            Self::Extension(extension) => {
                if let RegexExtension::VariableAlias { name, .. } = extension {
                    names.push(name.clone());
                }
                for child in extension.children() {
                    child.collect_interpolation_names(names);
                }
            }
            Self::Lookaround { assertion, .. } => assertion.collect_interpolation_names(names),
            Self::NamedLookaround { assertion, .. } => assertion.collect_interpolation_names(names),
            Self::ArrayInterpolation { .. }
            | Self::ArrayLookaround { .. }
            | Self::RegexValueInterpolation { .. }
            | Self::Callable { .. }
            | Self::SymbolicSubrule { .. }
            | Self::CodeAssertion { .. }
            | Self::CodeBlock { .. }
            | Self::InterpolatedBlock { .. } => {}
            Self::Literal(_)
            | Self::Quote(_)
            | Self::Subrule { .. }
            | Self::SubruleAlias { .. }
            | Self::AnchorBeginningOfString
            | Self::AnchorBeginningOfLine
            | Self::AnchorEndOfString
            | Self::AnchorEndOfLine
            | Self::AnchorLeftWordBoundary
            | Self::AnchorRightWordBoundary
            | Self::MatchFrom
            | Self::MatchTo
            | Self::AssertionPass
            | Self::AssertionFail
            | Self::CharClass(_)
            | Self::CharClassAssertion(_)
            | Self::InternalModifier { .. } => {}
        }
    }

    fn contains_array_interpolation(&self) -> bool {
        match self {
            Self::Interpolation { .. } => false,
            Self::ArrayInterpolation { .. } | Self::ArrayLookaround { .. } => true,
            Self::RegexValueInterpolation { .. } => false,
            Self::Callable { .. } | Self::SymbolicSubrule { .. } => false,
            Self::CodeAssertion { .. }
            | Self::CodeBlock { .. }
            | Self::InterpolatedBlock { .. } => false,
            Self::Sequence(nodes)
            | Self::Alternation(nodes)
            | Self::SequentialAlternation(nodes) => {
                nodes.iter().any(Self::contains_array_interpolation)
            }
            Self::Quantified { atom, quantifier } => {
                atom.contains_array_interpolation()
                    || quantifier
                        .separator
                        .as_ref()
                        .is_some_and(|separator| separator.node.contains_array_interpolation())
            }
            Self::Group(child) | Self::CapturingGroup(child) | Self::WithWhitespace(child) => {
                child.contains_array_interpolation()
            }
            Self::NamedCapture { regex, .. } => regex.contains_array_interpolation(),
            Self::Extension(extension) => extension
                .children()
                .into_iter()
                .any(Self::contains_array_interpolation),
            Self::Lookaround { assertion, .. } | Self::NamedLookaround { assertion, .. } => {
                assertion.contains_array_interpolation()
            }
            Self::Literal(_)
            | Self::Quote(_)
            | Self::Subrule { .. }
            | Self::SubruleAlias { .. }
            | Self::AnchorBeginningOfString
            | Self::AnchorBeginningOfLine
            | Self::AnchorEndOfString
            | Self::AnchorEndOfLine
            | Self::AnchorLeftWordBoundary
            | Self::AnchorRightWordBoundary
            | Self::MatchFrom
            | Self::MatchTo
            | Self::AssertionPass
            | Self::AssertionFail
            | Self::CharClass(_)
            | Self::CharClassAssertion(_)
            | Self::InternalModifier { .. } => false,
        }
    }

    fn contains_regex_value_interpolation(&self) -> bool {
        match self {
            Self::RegexValueInterpolation { .. } => true,
            Self::Sequence(nodes)
            | Self::Alternation(nodes)
            | Self::SequentialAlternation(nodes) => {
                nodes.iter().any(Self::contains_regex_value_interpolation)
            }
            Self::Quantified { atom, quantifier } => {
                atom.contains_regex_value_interpolation()
                    || quantifier.separator.as_ref().is_some_and(|separator| {
                        separator.node.contains_regex_value_interpolation()
                    })
            }
            Self::Group(child) | Self::CapturingGroup(child) | Self::WithWhitespace(child) => {
                child.contains_regex_value_interpolation()
            }
            Self::NamedCapture { regex, .. } => regex.contains_regex_value_interpolation(),
            Self::Extension(extension) => extension
                .children()
                .into_iter()
                .any(Self::contains_regex_value_interpolation),
            Self::Lookaround { assertion, .. } | Self::NamedLookaround { assertion, .. } => {
                assertion.contains_regex_value_interpolation()
            }
            Self::Literal(_)
            | Self::Quote(_)
            | Self::Subrule { .. }
            | Self::SubruleAlias { .. }
            | Self::Interpolation { .. }
            | Self::ArrayInterpolation { .. }
            | Self::ArrayLookaround { .. }
            | Self::Callable { .. }
            | Self::SymbolicSubrule { .. }
            | Self::CodeAssertion { .. }
            | Self::CodeBlock { .. }
            | Self::InterpolatedBlock { .. }
            | Self::AnchorBeginningOfString
            | Self::AnchorBeginningOfLine
            | Self::AnchorEndOfString
            | Self::AnchorEndOfLine
            | Self::AnchorLeftWordBoundary
            | Self::AnchorRightWordBoundary
            | Self::MatchFrom
            | Self::MatchTo
            | Self::AssertionPass
            | Self::AssertionFail
            | Self::CharClass(_)
            | Self::CharClassAssertion(_)
            | Self::InternalModifier { .. } => false,
        }
    }

    fn contains_anchor(&self) -> bool {
        match self {
            Self::AnchorBeginningOfString
            | Self::AnchorBeginningOfLine
            | Self::AnchorEndOfString
            | Self::AnchorEndOfLine
            | Self::AnchorLeftWordBoundary
            | Self::AnchorRightWordBoundary => true,
            Self::Sequence(nodes)
            | Self::Alternation(nodes)
            | Self::SequentialAlternation(nodes) => nodes.iter().any(Self::contains_anchor),
            Self::Quantified { atom, quantifier } => {
                atom.contains_anchor()
                    || quantifier
                        .separator
                        .as_ref()
                        .is_some_and(|separator| separator.node.contains_anchor())
            }
            Self::Group(child) | Self::CapturingGroup(child) | Self::WithWhitespace(child) => {
                child.contains_anchor()
            }
            Self::NamedCapture { regex, .. } => regex.contains_anchor(),
            Self::Extension(extension) => {
                extension.children().into_iter().any(Self::contains_anchor)
            }
            Self::Lookaround { assertion, .. } => assertion.contains_anchor(),
            Self::NamedLookaround { assertion, .. } => assertion.contains_anchor(),
            Self::MatchFrom
            | Self::MatchTo
            | Self::AssertionPass
            | Self::AssertionFail
            | Self::Literal(_)
            | Self::Quote(_)
            | Self::Subrule { .. }
            | Self::SubruleAlias { .. }
            | Self::Interpolation { .. }
            | Self::RegexValueInterpolation { .. }
            | Self::ArrayInterpolation { .. }
            | Self::ArrayLookaround { .. }
            | Self::Callable { .. }
            | Self::SymbolicSubrule { .. }
            | Self::CodeAssertion { .. }
            | Self::CodeBlock { .. }
            | Self::InterpolatedBlock { .. }
            | Self::CharClass(_)
            | Self::CharClassAssertion(_)
            | Self::InternalModifier { .. } => false,
        }
    }

    fn to_source(&self) -> String {
        match self {
            // A literal also holds escaped metacharacters (`a\#b` is the one
            // literal `a#b`), which need their backslash back.
            Self::Literal(text) => text
                .chars()
                .flat_map(|ch| {
                    if is_literal_char(ch) {
                        vec![ch]
                    } else {
                        vec!['\\', ch]
                    }
                })
                .collect(),
            // A single-quoted term interpolates nothing; spell it that way when
            // the text needs no escape, as it is most often written (rakudo
            // reports a `~` goal in its source form, quotes included).
            // The text stays single-quoted, as written: a double-quoted spelling
            // would interpolate `$`, `@`, `{`, `&` and the like out of the
            // literal. Only a quote, and a backslash that would otherwise
            // escape what follows it (another backslash, a quote, the closing
            // quote), are escaped.
            Self::Quote(text) => {
                let mut escaped = String::with_capacity(text.len() + 2);
                let mut chars = text.chars().peekable();
                while let Some(ch) = chars.next() {
                    let escape = match ch {
                        '\'' => true,
                        '\\' => matches!(chars.peek(), None | Some('\\') | Some('\'')),
                        _ => false,
                    };
                    if escape {
                        escaped.push('\\');
                    }
                    escaped.push(ch);
                }
                format!("'{escaped}'")
            }
            Self::Sequence(nodes) => {
                nodes
                    .iter()
                    .enumerate()
                    .fold(String::new(), |mut source, (index, node)| {
                        if index > 0 && has_whitespace_after(&nodes[index - 1]) {
                            source.push(' ');
                        }
                        source.push_str(&node.to_source());
                        source
                    })
            }
            Self::Alternation(nodes) => {
                nodes
                    .iter()
                    .enumerate()
                    .fold(String::new(), |mut source, (index, node)| {
                        if index > 0 {
                            if has_whitespace_after(&nodes[index - 1]) {
                                source.push(' ');
                            }
                            source.push('|');
                        }
                        source.push_str(&node.to_source());
                        source
                    })
            }
            Self::SequentialAlternation(nodes) => {
                nodes
                    .iter()
                    .enumerate()
                    .fold(String::new(), |mut source, (index, node)| {
                        if index > 0 {
                            if has_whitespace_after(&nodes[index - 1]) {
                                source.push(' ');
                            }
                            source.push_str("||");
                        }
                        source.push_str(&node.to_source());
                        source
                    })
            }
            // Whitespace written before the closing bracket is significant to a
            // rule, and the child's own source ends without it.
            Self::Group(child) => format!("[{}{}]", child.to_source(), trailing_space(child)),
            Self::CapturingGroup(child) => {
                format!("({}{})", child.to_source(), trailing_space(child))
            }
            Self::NamedCapture {
                name,
                array,
                hash,
                regex,
            } => {
                let sigil = if *hash {
                    '%'
                } else if *array {
                    '@'
                } else {
                    '$'
                };
                if !array && !hash && !name.is_empty() && name.bytes().all(|c| c.is_ascii_digit()) {
                    format!("${name} = {}", regex.to_source())
                } else {
                    format!("{sigil}<{name}>={}", regex.to_source())
                }
            }
            Self::Subrule {
                name,
                capturing,
                args,
            } => {
                let prefix = if *capturing { "" } else { "." };
                let Some(args) = args.as_deref() else {
                    return format!("<{prefix}{name}>");
                };
                if let Some(text) = args.sym_adverb() {
                    return format!("<{prefix}{name}:sym<{text}>>");
                }
                let rendered = args.source.clone().or_else(|| {
                    args.args
                        .iter()
                        .map(expression_source)
                        .collect::<Option<Vec<_>>>()
                        .map(|parts| parts.join(", "))
                });
                format!("<{prefix}{name}({})>", rendered.unwrap_or_default())
            }
            Self::SubruleAlias {
                alias,
                name,
                capturing,
                args,
            } => format!(
                "<{}>",
                subrule_alias_inner_source(alias, name, *capturing, args)
            ),
            Self::Lookaround {
                assertion,
                negated,
                is_behind,
            } => {
                let polarity = if *negated { '!' } else { '?' };
                let keyword = if *is_behind { "after" } else { "before" };
                format!(
                    "<{polarity}{keyword} {}{}>",
                    assertion.to_source(),
                    trailing_space(assertion)
                )
            }
            Self::NamedLookaround {
                assertion,
                is_behind,
                capturing,
            } => {
                let prefix = if *capturing { "" } else { "." };
                let keyword = if *is_behind { "after" } else { "before" };
                format!(
                    "<{prefix}{keyword} {}{}>",
                    assertion.to_source(),
                    trailing_space(assertion)
                )
            }
            Self::Interpolation { name, .. } => format!("${name}"),
            Self::RegexValueInterpolation { name, sigil, .. } => {
                format!("<{sigil}{name}>")
            }
            Self::ArrayInterpolation { name, .. } => format!("@{name}"),
            Self::ArrayLookaround { name, negated } => {
                let marker = if *negated { '!' } else { '?' };
                format!("<{marker}@{name}>")
            }
            Self::Callable {
                name,
                args,
                arg_source,
            } => {
                if args.is_empty() {
                    format!("<&{name}>")
                } else {
                    let rendered = arg_source.clone().or_else(|| {
                        args.iter()
                            .map(expression_source)
                            .collect::<Option<Vec<_>>>()
                            .map(|parts| parts.join(", "))
                    });
                    format!("<&{name}({})>", rendered.unwrap_or_default())
                }
            }
            Self::SymbolicSubrule {
                source, capturing, ..
            } => format!("<{}::({source})>", if *capturing { "" } else { "." }),
            Self::CodeAssertion { code, negated, .. } => {
                let marker = if *negated { '!' } else { '?' };
                format!("<{marker}{{{code}}}>")
            }
            Self::CodeBlock { code, .. } => format!("{{{code}}}"),
            Self::InterpolatedBlock { code, .. } => format!("<{{{code}}}>"),
            Self::Quantified { atom, quantifier } => quantified_source(atom, quantifier, false),
            Self::AnchorBeginningOfString => "^".to_string(),
            Self::AnchorBeginningOfLine => "^^".to_string(),
            Self::AnchorEndOfString => "$".to_string(),
            Self::AnchorEndOfLine => "$$".to_string(),
            Self::AnchorLeftWordBoundary => "<<".to_string(),
            Self::AnchorRightWordBoundary => ">>".to_string(),
            Self::MatchFrom => "<(".to_string(),
            Self::AssertionPass => "<?>".to_string(),
            Self::AssertionFail => "<!>".to_string(),
            Self::MatchTo => ")>".to_string(),
            Self::CharClass(atom) => atom.to_source(),
            Self::CharClassAssertion(elements) => enumeration::assertion_source(elements),
            Self::InternalModifier {
                kind,
                long,
                negated,
            } => {
                let (short, long_name) = kind.spellings();
                let name = if *long { long_name } else { short };
                format!(":{}{name}", if *negated { "!" } else { "" })
            }
            Self::WithWhitespace(child) => match child.as_ref() {
                Self::Quantified { atom, quantifier } if quantifier.separator.is_some() => {
                    quantified_source(atom, quantifier, true)
                }
                _ => child.to_source(),
            },
            Self::Extension(extension) => extension.to_source(),
        }
    }
}

/// `atom` under `quantifier`; `spaced` when whitespace was written between
/// them (`a ** 2`).
// Cost: O(1).
fn quantified(atom: RegexNode, quantifier: RegexQuantifier, spaced: bool) -> RegexNode {
    let atom = if spaced {
        RegexNode::WithWhitespace(Box::new(atom))
    } else {
        atom
    };
    RegexNode::Quantified {
        atom: Box::new(atom),
        quantifier,
    }
}

/// `node`, wrapped in `WithWhitespace` when `spaced`.
// Cost: O(1).
fn spaced(node: RegexNode, spaced: bool) -> RegexNode {
    if spaced {
        RegexNode::WithWhitespace(Box::new(node))
    } else {
        node
    }
}

/// A character that stands for itself in regex source: a word character, or
/// a combining mark continuing one (`क्ष`).
// Cost: O(1).
fn is_literal_char(ch: char) -> bool {
    ch.is_alphanumeric() || ch == '_' || unicode_normalization::char::is_combining_mark(ch)
}

fn sequence_for_multichar_literal(node: RegexNode) -> RegexNode {
    match node {
        RegexNode::Literal(text) if text.chars().count() > 1 => {
            RegexNode::Sequence(vec![RegexNode::Literal(text)])
        }
        RegexNode::WithWhitespace(inner) if matches!(inner.as_ref(), RegexNode::Literal(text) if text.chars().count() > 1) => {
            RegexNode::Sequence(vec![RegexNode::WithWhitespace(inner)])
        }
        node => node,
    }
}

fn collapse_alternation(nodes: Vec<RegexNode>) -> RegexNode {
    let mut nodes = nodes.into_iter();
    let Some(first) = nodes.next() else {
        return RegexNode::Alternation(Vec::new());
    };
    let Some(second) = nodes.next() else {
        return first;
    };
    let mut alternatives = vec![first, second];
    alternatives.extend(nodes);
    RegexNode::Alternation(alternatives)
}

fn has_whitespace_after(node: &RegexNode) -> bool {
    // A modifier is never wrapped, but its source needs a separator so the
    // following atom does not run into its name (`:i foo`, not `:ifoo`).
    is_modifier(node) || ends_with_whitespace(node)
}

/// An internal modifier (`:i`, `:dba('x')`): whitespace after it is not
/// significant, so it is never wrapped.
// Cost: O(1).
fn is_modifier(node: &RegexNode) -> bool {
    matches!(
        node,
        RegexNode::InternalModifier { .. } | RegexNode::Extension(RegexExtension::Dba(_))
    )
}

/// Render whitespace inside a quantifier rather than moving it past its separator.
// Cost: O(n), n = source size of the atom and quantifier.
fn quantified_source(
    atom: &RegexNode,
    quantifier: &RegexQuantifier,
    before_separator: bool,
) -> String {
    format!(
        "{}{}{}",
        atom.to_source(),
        trailing_space(atom),
        quantifier.to_source(before_separator)
    )
}

/// Render the small expression subset needed when a hand-built RakuAST
/// callable is lowered back to the existing string-based regex parser.
/// Parser-created trees retain their exact argument source in
/// `RegexNode::Callable::arg_source`; this is only the construction fallback.
mod expression_source;
pub use expression_source::expression_argument_source;
pub use expression_source::expression_source;
struct Parser {
    chars: Vec<char>,
    pos: usize,
    /// Bounds source-tree recursion before allocating nested atoms.
    atom_depth: usize,
    declaration: bool,
    allow_array_interpolation: bool,
    /// The unit offset of the source's first byte, when the source is the
    /// unit's own text (see [`RegexTree::parse_in_unit`]).
    unit_base: Option<usize>,
    /// Whether the regex is being parsed as part of a compilation unit's own
    /// parse (the `parse_in_unit` path), so its code blocks see the
    /// enclosing lexical scope's declarations (`sub dec($x)` called as the
    /// listop `dec ~$/`). A run-time parse has no enclosing unit scope.
    in_unit_parse: bool,
    /// Where the most recent embedded or declarator comment (`#`{..}`,
    /// `#|{..}`) ended, if `skip_whitespace` swallowed one. A quantifier right
    /// after a branch opener and such a comment (`|| #|{x}? 'b'`) is dropped
    /// by rakudo rather than refused; see `parse_sequence`.
    bracketed_comment_end: Option<usize>,
    /// Set by `parse_alternation` for the branch that follows an opener (`|`,
    /// `||`, or a group's `[` / `(`) and consumed by `parse_sequence`.
    after_branch_opener: bool,
    /// Whether whitespace matches here (`:s`).
    sigspace: bool,
    /// See [`UnitRegex::code_error`].
    code_error: Option<(usize, crate::ast::parse_failure::ParseFailure)>,
    /// See [`UnitRegex::spaces`]; positions in `chars`.
    spaces: Vec<usize>,
}

impl Parser {
    // Cost: O(n), n = length of `source`.
    fn new(
        source: &str,
        declaration: bool,
        allow_array_interpolation: bool,
        unit_base: Option<usize>,
        in_unit_parse: bool,
    ) -> Self {
        Parser {
            chars: source.chars().collect(),
            pos: 0,
            declaration,
            allow_array_interpolation,
            unit_base,
            in_unit_parse,
            atom_depth: 0,
            bracketed_comment_end: None,
            after_branch_opener: false,
            sigspace: false,
            code_error: None,
            spaces: Vec::new(),
        }
    }

    /// The tree of the whole source.
    // Cost: O(n), n = length of the source, plus the parse of its code blocks.
    fn parse_whole(&mut self) -> Option<RegexTree> {
        let body = self.parse_alternation(&[])?;
        self.skip_whitespace();
        (self.pos == self.chars.len()).then_some(RegexTree {
            body: sequence_for_multichar_literal(body),
            match_immediately: false,
            adverbs: Vec::new(),
            declaration_kind: None,
            name_written: no_written_name(),
        })
    }

    /// The alternation of a group, whose modifiers end with it.
    // Cost: that of `parse_alternation`.
    fn parse_group(&mut self, stops: &[char]) -> Option<RegexNode> {
        let sigspace = self.sigspace;
        let inner = self.parse_alternation(stops);
        self.sigspace = sigspace;
        inner
    }

    /// Note the space after the literal that ends here when a literal follows
    /// it, as rakudo does: one blank and one word character, not quantified.
    // Cost: O(1).
    fn note_space(&mut self) {
        let next = |n: usize| self.chars.get(self.pos + n).copied();
        if !self.sigspace
            && next(0) == Some(' ')
            && next(1).is_some_and(is_literal_char)
            && !matches!(next(2), Some('*' | '+' | '?'))
            && !self.spaces.contains(&self.pos)
        {
            self.spaces.push(self.pos);
        }
    }

    fn parse_alternation(&mut self, stops: &[char]) -> Option<RegexNode> {
        // A leading `|` / `||` / `|||` (`[ | a | b ]`, a grammar's one-alternative-
        // per-line layout) opens no empty branch; rakudo drops it.
        let before_leading = self.pos;
        self.skip_whitespace();
        let leading_sequential = if self.consume_if('|') {
            let mut count = 1;
            while self.consume_if('|') {
                count += 1;
            }
            if count > 3 {
                return None;
            }
            if count == 2 {
                self.skip_leading_bar();
            }
            Some(count > 1)
        } else {
            self.pos = before_leading;
            None
        };
        // The first branch follows an opener when it is a group's (`stops` is
        // empty only at the top of a regex) or when a `|` / `||` was written.
        self.after_branch_opener = !stops.is_empty() || leading_sequential.is_some();
        // `/ && a /` and `/ || && a /` drop the leading `&&`; after a single
        // `|` it is a null regex.
        if leading_sequential != Some(false) {
            self.skip_leading_sequential_and();
        }
        let mut branches = vec![self.parse_conjunction(stops, leading_sequential == Some(true))?];
        let mut sequential_operators = Vec::new();
        while self.chars.get(self.pos) == Some(&'|') {
            let mut count = 0;
            while self.consume_if('|') {
                count += 1;
            }
            if count > 3 {
                return None;
            }
            let sequential = count > 1;
            sequential_operators.push(sequential);
            self.after_branch_opener = true;
            if count == 2 {
                self.skip_leading_bar();
            }
            if sequential {
                self.skip_leading_sequential_and();
            }
            branches.push(self.parse_conjunction(stops, sequential)?);
        }
        // RakuAST represents a multi-character literal branch as a
        // `Sequence`, even when that branch contains only the literal. Apply
        // the same normalization here so `bar||$x` retains the branch shape
        // independently of whether the separator is `|` or `||`.
        branches = branches
            .into_iter()
            .map(sequence_for_multichar_literal)
            .collect();
        if branches.len() == 1 {
            Some(branches.pop().unwrap())
        } else {
            // `||` binds less tightly than `|`: `a | b || c` is a
            // sequential alternation whose first branch is the ordinary
            // alternation `a | b`, while `a || b | c` keeps `b | c` as its
            // second branch. This is also the shape Rakudo exposes through
            // RakuAST::Regex::SequentialAlternation.
            let mut groups = Vec::new();
            let mut branch_iter = branches.into_iter();
            let first = branch_iter.next()?;
            let mut current = vec![first];
            for (sequential, branch) in sequential_operators.into_iter().zip(branch_iter) {
                if sequential {
                    groups.push(collapse_alternation(std::mem::take(&mut current)));
                }
                current.push(branch);
            }
            groups.push(collapse_alternation(current));
            if groups.len() == 1 {
                Some(collapse_alternation(groups))
            } else {
                Some(RegexNode::SequentialAlternation(groups))
            }
        }
    }

    /// Skip a `|` written after a `||` and a blank (`/a || | b/`), as it is
    /// skipped in `|||`.
    // Cost: O(w), w = leading whitespace.
    fn skip_leading_bar(&mut self) {
        let start = self.pos;
        self.skip_whitespace();
        if !(self.consume_if('|') && self.chars.get(self.pos) != Some(&'|')) {
            self.pos = start;
        }
    }

    /// Skip a `&` written before the first term of a conjunct.
    // Cost: O(w), w = leading whitespace.
    fn skip_leading_and(&mut self) {
        let start = self.pos;
        self.skip_whitespace();
        if !(self.consume_if('&') && self.chars.get(self.pos) != Some(&'&')) {
            self.pos = start;
        }
    }

    /// Skip a `&&` written before the first term of a branch.
    // Cost: O(w), w = leading whitespace.
    fn skip_leading_sequential_and(&mut self) {
        let start = self.pos;
        self.skip_whitespace();
        if !(self.consume_if('&') && self.consume_if('&')) {
            self.pos = start;
        }
    }

    /// `a & b` and `a && b` between sequences: `&&` binds looser than `&`
    /// (`a & b && c` is `(a & b) && c`) and both bind tighter than `|`.
    // Cost: O(n), n = size of the operands.
    fn parse_conjunction(
        &mut self,
        stops: &[char],
        sequential_interpolation: bool,
    ) -> Option<RegexNode> {
        // A leading `&` (`/a |& b/`, `/& a/`) opens no empty conjunct;
        // rakudo drops it, as it drops a leading `|`.
        self.skip_leading_and();
        let mut operands = vec![self.parse_sequence(stops, sequential_interpolation)?];
        let mut sequential_operators = Vec::new();
        while self.chars.get(self.pos) == Some(&'&') {
            self.pos += 1;
            let sequential = self.consume_if('&');
            if sequential {
                self.skip_leading_and();
            }
            sequential_operators.push(sequential);
            operands.push(self.parse_sequence(stops, false)?);
        }
        if operands.len() == 1 {
            return operands.pop();
        }
        let mut operands = operands.into_iter();
        let mut groups = Vec::new();
        let mut current = vec![operands.next()?];
        for (sequential, operand) in sequential_operators.into_iter().zip(operands) {
            if sequential {
                groups.push(std::mem::take(&mut current));
            }
            current.push(operand);
        }
        groups.push(current);
        let group = |mut operands: Vec<RegexNode>| {
            if operands.len() == 1 {
                operands.pop().unwrap_or(RegexNode::Sequence(Vec::new()))
            } else {
                RegexNode::Extension(RegexExtension::Conjunction(operands))
            }
        };
        let mut groups: Vec<RegexNode> = groups.into_iter().map(group).collect();
        Some(if groups.len() == 1 {
            groups.pop().unwrap_or(RegexNode::Sequence(Vec::new()))
        } else {
            RegexNode::Extension(RegexExtension::SequentialConjunction(groups))
        })
    }

    fn parse_sequence(
        &mut self,
        stops: &[char],
        sequential_interpolation: bool,
    ) -> Option<RegexNode> {
        let mut nodes = Vec::new();
        let mut sequential_interpolation = sequential_interpolation;
        let mut at_branch_opener = std::mem::take(&mut self.after_branch_opener);
        loop {
            let before = self.pos;
            self.skip_whitespace();
            let saw_whitespace = self.pos != before;
            // `|| #|{x}? 'b'`: right after a branch opener, a quantifier that
            // follows a bracketed comment quantifies nothing, and rakudo drops
            // it (measured: `?`, `*`, `+`, `??` alike; with no comment, after
            // a line comment, or outside a branch it is `Quantifier quantifies
            // nothing`). ANTLR4::Grammar emits `#|{action}?` for a semantic
            // predicate at the start of a branch.
            if at_branch_opener
                && nodes.is_empty()
                && self.bracketed_comment_end.is_some_and(|end| {
                    end <= self.pos && self.chars[end..self.pos].iter().all(|c| c.is_whitespace())
                })
                && matches!(self.chars.get(self.pos), Some('*' | '+' | '?'))
                && self.parse_quantifier().is_some()
            {
                continue;
            }
            at_branch_opener = at_branch_opener && nodes.is_empty();
            let Some(&ch) = self.chars.get(self.pos) else {
                if saw_whitespace {
                    wrap_last_with_whitespace(&mut nodes);
                }
                break;
            };
            // `)>` ends the match, even inside a capturing group.
            let match_to = ch == ')' && self.chars.get(self.pos + 1) == Some(&'>');
            if (stops.contains(&ch) && !match_to)
                || ch == '|'
                || (ch == '&' && !self.at_code_variable())
            {
                if saw_whitespace {
                    wrap_last_with_whitespace(&mut nodes);
                }
                break;
            }
            if ch == '~' && !nodes.is_empty() {
                let tilde = self.parse_tilde(stops)?;
                self.push_term(&mut nodes, tilde, saw_whitespace);
                continue;
            }
            let mut atom = self.parse_atom(stops, sequential_interpolation)?;
            // Rakudo marks only the first interpolation after `||`; nested
            // groups and later atoms retain their ordinary non-sequential
            // interpolation shape.
            sequential_interpolation = false;
            // `a ** 2` / `<w> +` may put whitespace before the quantifier;
            // rakudo then wraps the atom in `WithWhitespace`. A bare `*`, `+`
            // or `?` can only be a quantifier there, never an atom.
            let before_quantifier = self.pos;
            self.skip_whitespace();
            let spaced_quantifier = self.pos != before_quantifier
                && matches!(self.chars.get(self.pos), Some('*' | '+' | '?'));
            if !spaced_quantifier {
                self.pos = before_quantifier;
            }
            let quantifier = self.parse_quantifier();
            if spaced_quantifier && quantifier.is_none() {
                return None;
            }
            if let Some(mut quantifier) = quantifier {
                let mut spaced_separator = false;
                if let Some((separator, whitespace_before)) = self.parse_separator() {
                    quantifier.separator = Some(Box::new(separator));
                    spaced_separator = whitespace_before;
                }
                // A quantifier binds to the final atom, not to a run of
                // adjacent literal characters (`ab+` means `a` then `b+`).
                // Keep the measured RakuAST shape and let execution lowering
                // preserve the same boundary.
                if let RegexNode::Literal(text) = &mut atom
                    && text.chars().count() > 1
                {
                    let last = text.pop().expect("literal has more than one character");
                    let prefix = std::mem::take(text);
                    self.push_term(&mut nodes, RegexNode::Literal(prefix), saw_whitespace);
                    let quantified = quantified(
                        RegexNode::Literal(last.to_string()),
                        quantifier,
                        spaced_quantifier,
                    );
                    // The prefix took the whitespace written before it.
                    nodes.push(spaced(quantified, spaced_separator));
                    continue;
                }
                atom = spaced(
                    quantified(atom, quantifier, spaced_quantifier),
                    spaced_separator,
                );
            }
            // `'a' : 'b'`: whitespace may precede the modifier; rakudo then
            // wraps the atom in `WithWhitespace` inside the modified atom.
            let before_modifier = self.pos;
            self.skip_whitespace();
            let spaced_modifier = self.pos != before_modifier;
            let backtrack = self.parse_atom_backtrack();
            if backtrack.is_none() {
                self.pos = before_modifier;
            }
            let mut term_whitespace = saw_whitespace;
            if let Some(backtrack) = backtrack {
                // The control binds to the final character of a literal run
                // (`host:` is `hos` then `t:`), as a quantifier does above.
                if let RegexNode::Literal(text) = &mut atom
                    && text.chars().count() > 1
                {
                    let last = text.pop().expect("literal has more than one character");
                    let prefix = std::mem::take(text);
                    self.push_term(&mut nodes, RegexNode::Literal(prefix), saw_whitespace);
                    *text = last.to_string();
                    term_whitespace = false;
                }
                if spaced_modifier {
                    atom = RegexNode::WithWhitespace(Box::new(atom));
                }
                atom = RegexNode::Extension(RegexExtension::BacktrackModified {
                    atom: Box::new(atom),
                    backtrack,
                });
            }
            self.push_term(&mut nodes, atom, term_whitespace);
        }

        if nodes.is_empty() {
            return None;
        }
        if nodes.len() == 1 {
            Some(nodes.pop().unwrap())
        } else {
            Some(RegexNode::Sequence(nodes))
        }
    }

    /// Append a parsed term to a sequence. `saw_whitespace` says whether
    /// whitespace was written before it. A literal written right after
    /// another one joins it, as in rakudo (`a\#b` is the one literal `a#b`).
    // Cost: O(n), n = length of the joined literal.
    fn push_term(&self, nodes: &mut Vec<RegexNode>, term: RegexNode, saw_whitespace: bool) {
        if !saw_whitespace
            && let RegexNode::Literal(text) = &term
            && let Some(RegexNode::Literal(previous)) = nodes.last_mut()
        {
            previous.push_str(text);
            return;
        }
        if self.declaration {
            // WithWhitespace belongs to the term before a written space.
            // The root declaration gets one implicit final wrapper, while
            // nested groups only retain wrappers caused by their own
            // written whitespace. This is the distinction Rakudo exposes
            // for `rule x { a[bc]d }`.
            if saw_whitespace {
                wrap_last_with_whitespace(nodes);
            }
        } else if saw_whitespace
            && nodes.last().is_some_and(|n| !is_modifier(n))
            && let Some(previous) = nodes.pop()
        {
            nodes.push(RegexNode::WithWhitespace(Box::new(previous)));
        }
        nodes.push(term);
    }

    /// `:i` / `:ignorecase` / `:m` / `:ignoremark` / `:s` / `:r` and their
    /// long names, optionally negated (`:!i`) or with an integer argument
    /// (`:i(0)`, `:1i`). Any other adverb stays outside the tree.
    // Cost: O(k), k = length of the adverb name and its argument.
    fn parse_internal_modifier(&mut self) -> Option<RegexNode> {
        let start = self.pos;
        self.pos += 1;
        let negated = self.consume_if('!');
        // `:1i` / `:0ignorecase`: the integer argument written before the name.
        let digits_start = self.pos;
        while !negated && self.chars.get(self.pos).is_some_and(char::is_ascii_digit) {
            self.pos += 1;
        }
        let numeric_prefix = (self.pos > digits_start)
            .then(|| self.chars[digits_start..self.pos].iter().any(|c| *c != '0') as u8);
        let name_start = self.pos;
        while self
            .chars
            .get(self.pos)
            .is_some_and(|c| c.is_alphanumeric() || *c == '_' || *c == '-')
        {
            self.pos += 1;
        }
        let name: String = self.chars[name_start..self.pos].iter().collect();
        if name == "dba" && !negated && numeric_prefix.is_none() {
            return self.parse_dba().or_else(|| {
                self.pos = start;
                None
            });
        }
        let (kind, long) = match name.as_str() {
            "i" => (RegexModifierKind::IgnoreCase, false),
            "ignorecase" => (RegexModifierKind::IgnoreCase, true),
            "m" => (RegexModifierKind::IgnoreMark, false),
            "ignoremark" => (RegexModifierKind::IgnoreMark, true),
            "s" => (RegexModifierKind::Sigspace, false),
            "sigspace" => (RegexModifierKind::Sigspace, true),
            "r" => (RegexModifierKind::Ratchet, false),
            "ratchet" => (RegexModifierKind::Ratchet, true),
            _ => {
                self.pos = start;
                return None;
            }
        };
        // `:i(0)` / `:0i`: an integer argument switches the mode off when it
        // is zero (rakudo's tree shows it as `negated`). An argument that is
        // not an integer literal (`:i($x)`) is the next atom. A negated adverb
        // takes no argument: in `:!i(1)` the `(1)` is the next atom. A `<` or
        // `[` right after the adverb starts the next atom, as in rakudo
        // (`:i<[ab]>`).
        let mut negated = negated;
        if let Some(value) = numeric_prefix {
            negated = value == 0;
        } else if !negated && self.chars.get(self.pos) == Some(&'(') {
            let arg_start = self.pos + 1;
            let mut arg_end = arg_start;
            while self.chars.get(arg_end).is_some_and(char::is_ascii_digit) {
                arg_end += 1;
            }
            // Any other argument (`:i(True)`) is, in rakudo's tree, the next
            // atom: a capturing group after the bare modifier (#22962).
            if arg_end > arg_start && self.chars.get(arg_end) == Some(&')') {
                negated = self.chars[arg_start..arg_end].iter().all(|c| *c == '0');
                self.pos = arg_end + 1;
            }
        }
        if matches!(kind, RegexModifierKind::Sigspace) {
            self.sigspace = !negated;
        }
        Some(RegexNode::InternalModifier {
            kind,
            long,
            negated,
        })
    }

    /// The rest of `:dba('name')` / `:dba("name")` after the adverb name:
    /// rakudo takes only a literal string there.
    // Cost: O(k), k = length of the argument.
    fn parse_dba(&mut self) -> Option<RegexNode> {
        if self.chars.get(self.pos) != Some(&'(') {
            return None;
        }
        let quote = *self.chars.get(self.pos + 1)?;
        if !matches!(quote, '\'' | '"') {
            return None;
        }
        let mut i = self.pos + 2;
        let mut name = String::new();
        loop {
            match *self.chars.get(i)? {
                '\\' => {
                    name.push(*self.chars.get(i + 1)?);
                    i += 2;
                }
                c if c == quote => break,
                c => {
                    name.push(c);
                    i += 1;
                }
            }
        }
        if self.chars.get(i + 1) != Some(&')') {
            return None;
        }
        self.pos = i + 2;
        Some(RegexNode::Extension(RegexExtension::Dba(name)))
    }

    fn parse_code_assertion(&mut self, negated: bool) -> Option<RegexNode> {
        let start = self.pos;
        let (code, body) = self.parse_code_body()?;
        if self.chars.get(self.pos) != Some(&'>') {
            self.pos = start;
            return None;
        }
        self.pos += 1; // '>'
        Some(RegexNode::CodeAssertion {
            code,
            negated,
            body,
        })
    }

    fn parse_code_interpolation(&mut self, sequential: bool) -> Option<RegexNode> {
        let start = self.pos;
        let (code, body) = self.parse_code_body()?;
        if self.chars.get(self.pos) != Some(&'>') {
            self.pos = start;
            return None;
        }
        self.pos += 1; // '>'
        Some(RegexNode::InterpolatedBlock {
            code,
            body,
            sequential,
        })
    }

    fn parse_callable(&mut self, start: usize) -> Option<RegexNode> {
        self.pos += 1; // '&'
        // `<&$var(...)>` calls the Callable a scalar holds; the name keeps
        // its `$`.
        let scalar = self.consume_if('$');
        let Some(name) = self.parse_variable_name() else {
            self.pos = start;
            return None;
        };
        let mut name = if scalar { format!("${name}") } else { name };
        // `<&Pkg::name>`: a package-qualified routine. A `::` is part of the
        // name; only a lone `:` opens the colon-argument form.
        while !scalar
            && self.chars.get(self.pos) == Some(&':')
            && self.chars.get(self.pos + 1) == Some(&':')
            && self
                .chars
                .get(self.pos + 2)
                .is_some_and(|ch| ch.is_alphabetic() || *ch == '_')
        {
            self.pos += 2;
            let Some(part) = self.parse_variable_name() else {
                self.pos = start;
                return None;
            };
            name.push_str("::");
            name.push_str(&part);
        }
        self.skip_whitespace();
        let mut args = Vec::new();
        let mut arg_source = None;
        if self.consume_if('(') {
            let args_start = self.pos;
            self.skip_whitespace();
            if self.chars.get(self.pos) != Some(&')') {
                let remaining: String = self.chars[self.pos..].iter().collect();
                let Some((rest, parsed_args)) =
                    crate::parser::parse_regex_call_arg_list(&remaining)
                else {
                    self.pos = start;
                    return None;
                };
                let consumed = remaining.chars().count() - rest.chars().count();
                self.pos += consumed;
                args = parsed_args;
                if !args.is_empty() {
                    arg_source = Some(self.chars[args_start..self.pos].iter().collect());
                }
            }
            if !self.consume_if(')') {
                self.pos = start;
                return None;
            }
        } else if self.consume_if(':') {
            let args_start = self.pos;
            self.skip_whitespace();
            let mut paren_depth = 0usize;
            let mut bracket_depth = 0usize;
            let mut brace_depth = 0usize;
            let mut angle_depth = 0usize;
            let mut quote = None;
            let mut escaped = false;
            let mut args_end = None;
            for (index, &ch) in self.chars.iter().enumerate().skip(self.pos) {
                if escaped {
                    escaped = false;
                    continue;
                }
                if ch == '\\' {
                    escaped = true;
                    continue;
                }
                if let Some(closer) = quote {
                    if ch == closer {
                        quote = None;
                    }
                    continue;
                }
                match ch {
                    '\'' | '"' => quote = Some(ch),
                    '(' => paren_depth += 1,
                    ')' if paren_depth > 0 => paren_depth -= 1,
                    '[' => bracket_depth += 1,
                    ']' if bracket_depth > 0 => bracket_depth -= 1,
                    '{' => brace_depth += 1,
                    '}' if brace_depth > 0 => brace_depth -= 1,
                    '<' => angle_depth += 1,
                    '>' if angle_depth > 0 => angle_depth -= 1,
                    '>' if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 => {
                        args_end = Some(index);
                        break;
                    }
                    _ => {}
                }
            }
            let Some(args_end) = args_end else {
                self.pos = start;
                return None;
            };
            let remaining: String = self.chars[self.pos..args_end].iter().collect();
            if !remaining.is_empty() {
                let Some((rest, parsed_args)) =
                    crate::parser::parse_regex_call_arg_list(&remaining)
                else {
                    self.pos = start;
                    return None;
                };
                if !rest.is_empty() {
                    self.pos = start;
                    return None;
                }
                args = parsed_args;
                if !args.is_empty() {
                    arg_source = Some(self.chars[args_start..args_end].iter().collect());
                }
            }
            self.pos = args_end;
        }
        if !self.consume_if('>') {
            self.pos = start;
            return None;
        }
        Some(RegexNode::Callable {
            name,
            args,
            arg_source,
        })
    }

    fn parse_code_block(&mut self) -> Option<RegexNode> {
        let (code, body) = self.parse_code_body()?;
        Some(RegexNode::CodeBlock { code, body })
    }

    fn parse_code_body(&mut self) -> Option<(String, Vec<crate::ast::Stmt>)> {
        let start = self.pos;
        self.pos += 1; // '{'
        let body_start = self.pos;
        let Some(length) = crate::regex_code_nested::code_block_body_len(&self.chars[body_start..])
        else {
            self.pos = start;
            return None;
        };
        self.pos = body_start + length;
        let code: String = self.chars[body_start..self.pos].iter().collect();
        self.pos += 1; // '}'
        let body = self.parse_code_at(body_start, &code);
        if body.is_none() {
            self.pos = start;
        }
        Some((code, body?))
    }

    /// The statements of `code`, the text at `start` of the regex. A failure
    /// is noted in `code_error`.
    // Cost: O(s + n), s = `start`, n = length of `code`.
    fn parse_code_at(&mut self, start: usize, code: &str) -> Option<Vec<crate::ast::Stmt>> {
        let before: usize = self.chars[..start].iter().map(|c| c.len_utf8()).sum();
        let parsed = if self.in_unit_parse {
            let offset = self.unit_base.map(|base| base + before);
            crate::parser::parse_nested_block_fragment(code, offset)
        } else {
            crate::parser::parse_fragment(code)
        };
        match parsed {
            Ok((body, _)) => Some(body),
            Err(failure) => {
                let within: usize = code
                    .chars()
                    .take(failure.parse_pos().unwrap_or(0))
                    .map(char::len_utf8)
                    .sum();
                self.code_error.get_or_insert((before + within, failure));
                None
            }
        }
    }

    /// [`parse_subrule_target`] of `target`, whose text ends at `end` of the
    /// regex. What is wrong with its arguments is noted in `code_error`.
    // Cost: O(s + n), s = `end`, n = length of `target`.
    fn subrule_target(
        &mut self,
        target: &str,
        end: usize,
    ) -> Option<(String, Option<Box<SubruleArgs>>)> {
        let read = parse_subrule_target(target);
        if read.is_none()
            && let Some(at) = target.find(['(', ':'])
        {
            let args = target[at + 1..].trim_end();
            let args = match target[at..].starts_with('(') {
                true => args.strip_suffix(')').unwrap_or(args),
                false => args,
            };
            let start = end - target[at + 1..].chars().count();
            self.parse_code_at(start, args);
        }
        read
    }

    fn parse_literal(&mut self) -> Option<RegexNode> {
        // Regex declarators contain Main-slang code rather than regex source
        // terms.  Keeping a partial tree for one would route a declaration
        // through the value-aware matcher and change its writeback semantics
        // (notably for :temp and :constant).  The legacy parser remains the
        // execution and RakuAST boundary for these forms.
        if self.declaration && self.starts_embedded_declaration() {
            return None;
        }
        // Only word characters are literal in a regex; every other glyph is a
        // metacharacter (rakudo: "Unrecognized regex metacharacter ,"), so a
        // construct this tree does not model ends the literal and declines.
        let start = self.pos;
        while self
            .chars
            .get(self.pos)
            .is_some_and(|&ch| is_literal_char(ch))
        {
            self.pos += 1;
        }
        if self.pos == start {
            return None;
        }
        self.note_space();
        Some(RegexNode::Literal(
            self.chars[start..self.pos].iter().collect(),
        ))
    }

    fn starts_embedded_declaration(&self) -> bool {
        if self.chars.get(self.pos) != Some(&':') {
            return false;
        }
        let rest: String = self.chars[self.pos + 1..].iter().collect();
        crate::regex_source_scan::regex_declarator(&rest).is_some()
    }

    fn parse_interpolation(&mut self, sequential: bool) -> Option<RegexNode> {
        if self.chars.get(self.pos + 1) == Some(&'.') {
            return self.parse_twigil_interpolation(sequential);
        }
        self.pos += 1; // '$'
        // `$^a`: a placeholder parameter of the enclosing block.
        if self.consume_if('^') {
            let name = self.parse_variable_name()?;
            return Some(RegexNode::Extension(RegexExtension::Placeholder {
                name,
                sequential,
            }));
        }
        if self.consume_if('{') {
            let name = self.parse_twigil_variable_name()?;
            if !self.consume_if('}') {
                return None;
            }
            return Some(RegexNode::Interpolation { name, sequential });
        }
        let name = self.parse_twigil_variable_name()?;
        self.parse_variable_alias(name, sequential, false)
    }

    fn parse_array_interpolation(&mut self, sequential: bool) -> Option<RegexNode> {
        if matches!(self.chars.get(self.pos + 1), Some('.' | '^')) {
            return self.parse_twigil_interpolation(sequential);
        }
        // `@$ref`: the array a scalar holds.
        if self.chars.get(self.pos + 1) == Some(&'$') {
            let start = self.pos;
            self.pos += 2;
            let Some(name) = self.parse_variable_name() else {
                self.pos = start;
                return None;
            };
            return Some(RegexNode::Extension(
                RegexExtension::ContextualizedVariable {
                    sigil: '@',
                    name,
                    sequential,
                    assertion: false,
                },
            ));
        }
        self.pos += 1; // '@'
        let name = self.parse_twigil_variable_name()?;
        self.parse_variable_alias(name, sequential, true)
    }

    /// A variable name after its sigil, with an optional dynamic `*` twigil
    /// kept in front (`*x`), as the main parser names a dynamic variable.
    fn parse_twigil_variable_name(&mut self) -> Option<String> {
        let start = self.pos;
        let dynamic = self.consume_if('*');
        match self.parse_variable_name() {
            Some(name) if dynamic => Some(format!("*{name}")),
            Some(name) => Some(name),
            None => {
                self.pos = start;
                None
            }
        }
    }

    fn parse_subrule(&mut self) -> Option<RegexNode> {
        self.pos += 1; // '<'
        let start = self.pos;
        let mut angle_depth = 0usize;
        let mut quote = None;
        let mut escaped = false;
        while let Some(ch) = self.chars.get(self.pos) {
            if escaped {
                escaped = false;
                self.pos += 1;
                continue;
            }
            if *ch == '\\' {
                escaped = true;
                self.pos += 1;
                continue;
            }
            if let Some(end) = quote {
                if *ch == end {
                    quote = None;
                }
                self.pos += 1;
                continue;
            }
            // A hash-composer entry inside an argumented subrule contains a
            // fat arrow (`key => value`). Its `>` is not the closing angle of
            // the subrule, even though this scanner is otherwise looking for
            // that delimiter. Inside an angle colonpair value, `<->` and
            // `<=>` close that value instead of spelling an arrow.
            if *ch == '>'
                && angle_depth == 0
                && self.pos > start
                && matches!(self.chars.get(self.pos - 1), Some('=') | Some('-'))
            {
                // `=>` belongs to a hash-composer entry, while `->` starts
                // an explicit pointy block signature inside a colonpair
                // argument. Neither arrow terminates the surrounding
                // `<subrule(...)>` assertion.
                self.pos += 1;
                continue;
            }
            // The quoted value of a colon pair in the name (`x:sym«>»`).
            if matches!(*ch, '<' | '\u{ab}') && angle_depth == 0 {
                let name: String = self.chars[start..self.pos].iter().collect();
                if let Some(len) = crate::regex_named_lookup::name_colonpair_value_len(
                    &name,
                    &self.chars[self.pos..],
                ) {
                    self.pos += len;
                    continue;
                }
            }
            match *ch {
                // `with'hyphen`: an apostrophe between identifier characters
                // joins a name's parts, it opens no quote.
                '\'' if self.pos > start
                    && self.chars[self.pos - 1].is_alphanumeric()
                    && self
                        .chars
                        .get(self.pos + 1)
                        .is_some_and(|next| next.is_alphabetic() || *next == '_') => {}
                '\'' | '"' => quote = Some(*ch),
                '<' => angle_depth += 1,
                '>' if angle_depth > 0 => angle_depth -= 1,
                '>' => break,
                _ => {}
            }
            self.pos += 1;
        }
        if self.pos == start || !self.consume_if('>') {
            return None;
        }
        let contents: String = self.chars[start..self.pos - 1].iter().collect();
        if let Some((alias, target)) = split_subrule_alias(&contents) {
            // `<.x=alpha>` is `<x=alpha>` (rakudo's tree is the same, #22962).
            let alias = alias.trim();
            let alias = alias.strip_prefix('.').unwrap_or(alias);
            let target = target.trim();
            let (capturing, target) = if let Some(target) = target.strip_prefix('.') {
                (false, target.trim())
            } else {
                (true, target)
            };
            if is_simple_subrule_name(alias)
                && let Some((name, args)) = self.subrule_target(target, self.pos - 1)
                && is_subrule_name(&name)
            {
                return Some(RegexNode::SubruleAlias {
                    alias: alias.to_string(),
                    name,
                    capturing,
                    args,
                });
            }
            // `<q=::(EXPR)>`: an alias over a symbolic subrule call.
            if is_simple_subrule_name(alias)
                && let Some(call) = symbolic::parse(target, capturing)
            {
                return Some(RegexNode::Extension(RegexExtension::Alias {
                    alias: alias.to_string(),
                    assertion: Box::new(call),
                }));
            }
            // `<thing=@(EXPR)>` / `<x=$(EXPR)>`: an alias over an interpolated
            // expression (Raku: `Assertion::Alias` over an `InterpolatedVar`).
            if is_simple_subrule_name(alias)
                && capturing
                && matches!(
                    target.as_bytes(),
                    [b'$' | b'@' | b'%', b'(', ..] | [b'$' | b'@', b'$', ..]
                )
                && let Some(tree) =
                    RegexTree::parse_lookaround_body(&format!("<{target}>"), self.in_unit_parse)
                && matches!(
                    tree.body,
                    RegexNode::Extension(
                        RegexExtension::ContextualizedInterpolation { .. }
                            | RegexExtension::ContextualizedVariable { .. }
                    )
                )
            {
                return Some(RegexNode::Extension(RegexExtension::Alias {
                    alias: alias.to_string(),
                    assertion: Box::new(tree.body),
                }));
            }
            // `<rx=$r>` / `<foo=[bao]>` / `<wc=&wc>`: an alias over an
            // assertion that is no named subrule call.
            if is_simple_subrule_name(alias)
                && capturing
                && target.starts_with(['$', '@', '%', '&', '[', '-', '+', ':', '{'])
                && let Some(tree) =
                    RegexTree::parse_lookaround_body(&format!("<{target}>"), self.in_unit_parse)
                && matches!(
                    tree.body,
                    RegexNode::RegexValueInterpolation { .. }
                        | RegexNode::Callable { .. }
                        | RegexNode::CharClassAssertion(_)
                        | RegexNode::InterpolatedBlock { .. }
                        | RegexNode::ArrayInterpolation { .. }
                )
            {
                return Some(RegexNode::Extension(RegexExtension::Alias {
                    alias: alias.to_string(),
                    assertion: Box::new(tree.body),
                }));
            }
            // Any other assertion under an alias: `<x=?before a>`,
            // `<x=?{ 1 }>`, `<x=r a>`, `<x=y=alpha>` (#22962).
            if is_simple_subrule_name(alias)
                && capturing
                && let Some(tree) =
                    RegexTree::parse_lookaround_body(&format!("<{target}>"), self.in_unit_parse)
            {
                return Some(RegexNode::Extension(RegexExtension::Alias {
                    alias: alias.to_string(),
                    assertion: Box::new(tree.body),
                }));
            }
            return None;
        }
        let (capturing, name) = if let Some(name) = contents.strip_prefix('.') {
            (false, name)
        } else {
            (true, contents.as_str())
        };
        if let Some(node) = symbolic::parse(name, capturing) {
            return Some(node);
        }
        // `<x:sym<a b>>` has the whitespace in its name.
        let long_name = crate::regex_named_lookup::split_long_name(name).is_some();
        if let Some(split) = name.find(char::is_whitespace).filter(|_| !long_name) {
            let target = name[..split].trim();
            let arg = name[split..].trim();
            // `<.r a>` builds the same node as `<r a>` (#22962).
            if is_subrule_name(target) && !arg.is_empty() {
                let regex_arg = RegexTree::parse_static_with_options(
                    arg,
                    false,
                    true,
                    None,
                    self.in_unit_parse,
                )?;
                return Some(RegexNode::Extension(RegexExtension::NamedRegexArg {
                    name: target.to_string(),
                    regex_arg: Box::new(regex_arg.body),
                }));
            }
        }
        let (name, args) = self.subrule_target(name, self.pos - 1)?;
        is_subrule_name(&name).then(|| RegexNode::Subrule {
            name,
            capturing,
            args,
        })
    }

    /// `atom` with the backtracking control that follows it, if any. Whitespace
    /// may precede the control; rakudo then wraps the atom in `WithWhitespace`
    /// inside the modified atom.
    // Cost: O(w), w = the whitespace after the atom.
    fn backtrack_modified(&mut self, atom: RegexNode) -> RegexNode {
        let before = self.pos;
        self.skip_whitespace();
        let whitespace = self.pos != before;
        let Some(backtrack) = self.parse_atom_backtrack() else {
            self.pos = before;
            return atom;
        };
        RegexNode::Extension(RegexExtension::BacktrackModified {
            atom: Box::new(spaced(atom, whitespace)),
            backtrack,
        })
    }

    /// `:`, `:!` or `:?` written right after an atom: its own backtracking
    /// control. A modifier that could instead start something else (`a:i`, the
    /// cut `a::`) is not taken.
    // Cost: O(1).
    fn parse_atom_backtrack(&mut self) -> Option<RegexBacktrack> {
        if self.chars.get(self.pos) != Some(&':') {
            return None;
        }
        let (backtrack, width) = match self.chars.get(self.pos + 1) {
            // `:!r` / `:?x` negate or parameterise an adverb instead.
            Some('!' | '?')
                if self
                    .chars
                    .get(self.pos + 2)
                    .is_some_and(|next| next.is_alphanumeric()) =>
            {
                return None;
            }
            Some('!') => (RegexBacktrack::Greedy, 2),
            Some('?') => (RegexBacktrack::Frugal, 2),
            Some(next) if next.is_alphanumeric() || matches!(next, ':' | '_' | '<' | '[') => {
                return None;
            }
            _ => (RegexBacktrack::Ratchet, 1),
        };
        self.pos += width;
        Some(backtrack)
    }

    /// The index of the `)` that closes the `(` at `open`, reading strings,
    /// character classes and escapes over.
    // Cost: O(n), n = length up to the `)`.
    fn balanced_parens_end(&self, open: usize) -> Option<usize> {
        let mut depth = 0usize;
        let mut quote = None;
        let mut end = open;
        while let Some(&ch) = self.chars.get(end) {
            if let Some(closer) = quote {
                if ch == '\\' {
                    end += 1;
                } else if ch == closer {
                    quote = None;
                }
            } else {
                match ch {
                    '\\' => end += 1,
                    // A character class of a nested regex (`$( rx/<["']>/ )`):
                    // its quote characters are members, not string quotes.
                    '<' if self.chars.get(end + 1) == Some(&'[') => {
                        end += 2;
                        while let Some(&inner) = self.chars.get(end) {
                            if inner == ']' {
                                break;
                            }
                            end += if inner == '\\' { 2 } else { 1 };
                        }
                    }
                    '\'' | '"' => quote = Some(ch),
                    '(' | '[' | '{' => depth += 1,
                    ')' | ']' | '}' => {
                        depth = depth.checked_sub(1)?;
                        if depth == 0 {
                            break;
                        }
                    }
                    _ => {}
                }
            }
            end += 1;
        }
        if self.chars.get(end) != Some(&')') {
            return None;
        }
        Some(end)
    }

    /// `$(EXPR)`, `@(EXPR)`, `%(EXPR)`: an interpolated expression.
    // Cost: O(n), n = length of the expression.
    fn parse_contextualized_interpolation(&mut self, sequential: bool) -> Option<RegexNode> {
        let start = self.pos;
        let sigil = self.chars[start];
        let open = start + 1;
        let end = self.balanced_parens_end(open)?;
        let code: String = self.chars[open + 1..end].iter().collect();
        let body = self.parse_code_at(open + 1, &code)?;
        let statements = body
            .iter()
            .filter(|stmt| !matches!(stmt, crate::ast::Stmt::SetLine(..)))
            .count();
        if statements == 0 {
            return None;
        }
        self.pos = end + 1;
        Some(RegexNode::Extension(
            RegexExtension::ContextualizedInterpolation {
                sigil,
                sequential,
                assertion: false,
                code: Box::new(RegexCode { code, body }),
                bare: false,
            },
        ))
    }

    /// Whether the text here is a code variable (`&b`).
    // Cost: as [`crate::regex_source_scan::code_variable_end`].
    fn at_code_variable(&self) -> bool {
        crate::regex_source_scan::code_variable_end(&self.chars, self.pos).is_some()
    }

    /// `&b`: a code variable, whose value is matched as that of `$(&b)`.
    /// `&&b` is the variable in item context.
    // Cost: O(n), n = length of the name.
    fn parse_code_variable(&mut self, sequential: bool) -> Option<RegexNode> {
        let start = self.pos;
        let end = crate::regex_source_scan::code_variable_end(&self.chars, start)?;
        let bare = self.chars.get(start + 1) != Some(&'&');
        let start = if bare { start } else { start + 1 };
        let code: String = self.chars[start..end].iter().collect();
        let body = self.parse_code_at(start, &code)?;
        self.pos = end;
        Some(RegexNode::Extension(
            RegexExtension::ContextualizedInterpolation {
                sigil: '$',
                sequential,
                assertion: false,
                code: Box::new(RegexCode { code, body }),
                bare,
            },
        ))
    }

    /// `$.x`, `@.x`, `$^w`, `@^w`: a variable whose twigil makes its value the
    /// result of an expression (an accessor call, a placeholder parameter).
    /// `None` (position unchanged) for any other text.
    // Cost: O(n), n = length of the name.
    fn parse_twigil_interpolation(&mut self, sequential: bool) -> Option<RegexNode> {
        let start = self.pos;
        let sigil = self.chars[start];
        if !matches!(sigil, '$' | '@') || !matches!(self.chars.get(start + 1), Some('.' | '^')) {
            return None;
        }
        self.pos = start + 2;
        if self.parse_variable_name().is_none() {
            self.pos = start;
            return None;
        }
        // `$.x(1)`: a call with arguments is the contextualizer `$($.x(1))`.
        let called = self.chars[start + 1] == '.' && self.chars.get(self.pos) == Some(&'(');
        if called && let Some(close) = self.balanced_parens_end(self.pos) {
            self.pos = close + 1;
        }
        let code: String = self.chars[start..self.pos].iter().collect();
        let Some(body) = self.parse_code_at(start, &code) else {
            self.pos = start;
            return None;
        };
        Some(RegexNode::Extension(
            RegexExtension::ContextualizedInterpolation {
                sigil,
                sequential,
                assertion: false,
                code: Box::new(RegexCode { code, body }),
                bare: !called,
            },
        ))
    }

    /// `$<name>` that is not an alias: match what the capture matched. The name
    /// is whatever precedes the `>` (`$<s=x>` looks up the key `s=x`).
    // Cost: O(n), n = length of the name.
    fn parse_named_back_reference(&mut self) -> Option<RegexNode> {
        self.pos += 2; // '$<'
        let start = self.pos;
        while self
            .chars
            .get(self.pos)
            .is_some_and(|ch| *ch != '>' && !ch.is_whitespace())
        {
            self.pos += 1;
        }
        if self.pos == start || !self.consume_if('>') {
            return None;
        }
        let name: String = self.chars[start..self.pos - 1].iter().collect();
        // `$<a> = ...` is an alias that failed to parse, not a back-reference.
        let after = self.pos;
        self.skip_whitespace();
        let aliased = self.chars.get(self.pos) == Some(&'=');
        self.pos = after;
        (!aliased).then_some(RegexNode::Extension(RegexExtension::BackReferenceNamed(
            name,
        )))
    }

    /// `$0`: match what the numbered capture matched. The digits may be
    /// any decimal script's (`$٠` is `$0`).
    // Cost: O(n), n = number of digits.
    fn parse_positional_back_reference(&mut self) -> Option<RegexNode> {
        let mut end = self.pos + 1;
        let mut index: u32 = 0;
        while let Some(digit) = self
            .chars
            .get(end)
            .and_then(|c| crate::ucd::numeric::unicode_decimal_digit_value(*c))
        {
            index = index.checked_mul(10)?.checked_add(digit)?;
            end += 1;
        }
        if end == self.pos + 1 {
            return None;
        }
        self.pos = end;
        Some(RegexNode::Extension(
            RegexExtension::BackReferencePositional(index),
        ))
    }

    /// `< a b >`: a word list, which `<` followed by whitespace opens.
    // Cost: O(n), n = length of the list.
    fn parse_word_list(&mut self) -> Option<RegexNode> {
        let start = self.pos + 1;
        // A backslash escapes the next character (`< + \< \> >`), so an
        // escaped `>` does not close the list.
        let mut end = start;
        while end < self.chars.len() && self.chars[end] != '>' {
            end += if self.chars[end] == '\\' { 2 } else { 1 };
        }
        if end >= self.chars.len() {
            return None;
        }
        let text: String = self.chars[start..end].iter().collect();
        self.pos = end + 1;
        Some(RegexNode::Extension(RegexExtension::Words(text)))
    }

    /// `:my $x = 1;` / `:temp @*x;`: a statement run during the match, up to
    /// its `;`.
    // Cost: O(n), n = length of the statement.
    fn parse_statement(&mut self) -> Option<RegexNode> {
        let start = self.pos;
        // The declarator and the character after it.
        let letters = self.chars[start + 1..]
            .iter()
            .take_while(|ch| ch.is_alphabetic())
            .count();
        let opening: String = self.chars[start + 1..].iter().take(letters + 1).collect();
        crate::regex_source_scan::regex_declarator(&opening)?;
        // A declaration whose block ends its line (`:my token T { \d }`
        // then a newline) needs no `;`, as a statement in code does not.
        let len = crate::regex_code_nested::decl_clause_len(&self.chars[start + 1..])?;
        let last = start + len;
        let block_end = self.chars[last] != ';';
        let end = if block_end { last + 1 } else { last };
        let code: String = self.chars[start + 1..end].iter().collect();
        let body = self.parse_code_at(start + 1, &code)?;
        let statements = body
            .iter()
            .filter(|stmt| !matches!(stmt, crate::ast::Stmt::SetLine(..)))
            .count();
        if statements != 1 {
            return None;
        }
        self.pos = if block_end { end } else { end + 1 };
        // The line break that ends such a declaration is its terminator,
        // not whitespace after it (rakudo wraps no `WithWhitespace`).
        if block_end {
            while self.chars.get(self.pos).is_some_and(|c| c.is_whitespace()) {
                self.pos += 1;
            }
        }
        crate::rakuast::pattern_declarations::note_clause();
        if self.in_unit_parse {
            crate::parser::register_pattern_terms(&body);
        }
        Some(RegexNode::Extension(RegexExtension::Statement(Box::new(
            RegexCode { code, body },
        ))))
    }

    /// `~ GOAL EXPR`, after the term it follows: `EXPR` must match, then
    /// `GOAL`. Each of the two takes the whitespace written after it, as
    /// terms of a sequence do.
    // Cost: O(n), n = size of the two terms.
    fn parse_tilde(&mut self, stops: &[char]) -> Option<RegexNode> {
        self.pos += 1; // '~'
        self.skip_whitespace();
        // A space inside the goal or the expression, or after them, is no worry.
        let sigspace = std::mem::replace(&mut self.sigspace, true);
        let goal = self.parse_atom(stops, false);
        // The goal may be quantified too (`a ~ b* % "," a`).
        let goal = self.parse_quantified_tail(goal?)?;
        let before = self.pos;
        self.skip_whitespace();
        let goal = spaced(goal, self.pos != before);
        let expr = self.parse_atom(stops, false);
        self.sigspace = sigspace;
        let expr = self.parse_quantified_tail(expr?)?;
        let before = self.pos;
        self.skip_whitespace();
        let expr = spaced(expr, self.pos != before);
        Some(RegexNode::Extension(RegexExtension::Tilde {
            goal: Box::new(goal),
            expr: Box::new(expr),
        }))
    }

    /// The quantifier (`+`, `**2`, `+ % ','`) written after `atom`, as in the
    /// sequence loop, for a position that holds a single atom (the `~` expression).
    // Cost: O(q), q = length of the quantifier and separator source.
    fn parse_quantified_tail(&mut self, atom: RegexNode) -> Option<RegexNode> {
        let before_quantifier = self.pos;
        self.skip_whitespace();
        let spaced_quantifier = self.pos != before_quantifier
            && matches!(self.chars.get(self.pos), Some('*' | '+' | '?'));
        if !spaced_quantifier {
            self.pos = before_quantifier;
        }
        let Some(mut quantifier) = self.parse_quantifier() else {
            return if spaced_quantifier { None } else { Some(atom) };
        };
        let mut spaced_separator = false;
        if let Some((separator, whitespace_before)) = self.parse_separator() {
            quantifier.separator = Some(Box::new(separator));
            spaced_separator = whitespace_before;
        }
        Some(spaced(
            quantified(atom, quantifier, spaced_quantifier),
            spaced_separator,
        ))
    }

    fn parse_variable_name(&mut self) -> Option<String> {
        let start = self.pos;
        let first = self.chars.get(self.pos).copied()?;
        if !first.is_alphabetic() && first != '_' {
            return None;
        }
        self.pos += 1;
        while let Some(ch) = self.chars.get(self.pos).copied() {
            let hyphen = ch == '-'
                && self
                    .chars
                    .get(self.pos + 1)
                    .is_some_and(|next| next.is_alphabetic() || *next == '_');
            // `$Pkg::var`: a package-qualified name continues past `::`.
            let qualified = ch == ':'
                && self.chars.get(self.pos + 1) == Some(&':')
                && self
                    .chars
                    .get(self.pos + 2)
                    .is_some_and(|next| next.is_alphabetic() || *next == '_');
            if qualified {
                self.pos += 2;
            } else if ch.is_alphanumeric() || ch == '_' || hyphen {
                self.pos += 1;
            } else {
                break;
            }
        }
        Some(self.chars[start..self.pos].iter().collect())
    }

    /// Skip whitespace only: inside a character class a `#` is a member.
    // Cost: O(n), n = length of the skipped whitespace.
    fn skip_plain_whitespace(&mut self) {
        while self
            .chars
            .get(self.pos)
            .is_some_and(|ch| ch.is_whitespace())
        {
            self.pos += 1;
        }
    }

    /// Skip whitespace and comments: a regex's whitespace is the main
    /// language's `ws`, so `# line`, `#`(embedded)` and `#|{declarator}`
    /// comments count as written whitespace.
    // Cost: O(n), n = length of the skipped whitespace and comments.
    fn skip_whitespace(&mut self) {
        loop {
            while self
                .chars
                .get(self.pos)
                .is_some_and(|ch| ch.is_whitespace())
            {
                self.pos += 1;
            }
            if self.chars.get(self.pos) != Some(&'#') {
                return;
            }
            self.skip_comment();
        }
    }

    /// Skip the comment at the `#` under the cursor: an embedded or
    /// declarator one (`#`(..)`, `#|{..}`), else the rest of the line.
    // Cost: O(n), n = length of the comment and the rest of the pattern.
    fn skip_comment(&mut self) {
        let rest: String = self.chars[self.pos..].iter().collect();
        if let Some(after) = crate::parser::helpers::skip_bracketed_comment(&rest) {
            self.pos += rest.chars().count() - after.chars().count();
            self.bracketed_comment_end = Some(self.pos);
        } else {
            while self.chars.get(self.pos).is_some_and(|&ch| ch != '\n') {
                self.pos += 1;
            }
        }
    }

    fn consume_if(&mut self, expected: char) -> bool {
        if self.chars.get(self.pos).copied() == Some(expected) {
            self.pos += 1;
            true
        } else {
            false
        }
    }
}

/// Split the alias assignment in `<alias=name>` without mistaking an equals
/// sign inside an argument expression (most notably a hash-composer `=>`) for
/// the alias delimiter.
fn split_subrule_alias(source: &str) -> Option<(&str, &str)> {
    let mut delimiters = Vec::new();
    let mut quote = None;
    let mut escaped = false;
    for (index, ch) in source.char_indices() {
        if escaped {
            escaped = false;
            continue;
        }
        if ch == '\\' {
            escaped = true;
            continue;
        }
        if let Some(end) = quote {
            if ch == end {
                quote = None;
            }
            continue;
        }
        match ch {
            // `x'y`: an apostrophe between identifier characters joins a
            // name's parts (`<x'y=alpha>`, #22962), it opens no quote.
            '\'' if source[..index]
                .chars()
                .next_back()
                .is_some_and(char::is_alphanumeric)
                && source[index + 1..]
                    .chars()
                    .next()
                    .is_some_and(|next| next.is_alphabetic() || next == '_') => {}
            '\'' | '"' => quote = Some(ch),
            '(' | '[' | '{' | '<' => delimiters.push(ch),
            ')' if delimiters.last() == Some(&'(') => {
                delimiters.pop();
            }
            ']' if delimiters.last() == Some(&'[') => {
                delimiters.pop();
            }
            '}' if delimiters.last() == Some(&'{') => {
                delimiters.pop();
            }
            '>' if delimiters.last() == Some(&'<') => {
                delimiters.pop();
            }
            '=' if delimiters.is_empty()
                && !source[index + ch.len_utf8()..].starts_with('>')
                && !source[..index].ends_with('=') =>
            {
                return Some((&source[..index], &source[index + ch.len_utf8()..]));
            }
            _ => {}
        }
    }
    None
}

fn is_simple_subrule_name(name: &str) -> bool {
    let mut chars = name.chars();
    let Some(first) = chars.next() else {
        return false;
    };
    if !(first.is_alphabetic() || first == '_') {
        return false;
    }
    // A name may join its parts with `-` or `'` (`with'hyphen`), the
    // apostrophe only between identifier characters as in the main language.
    let mut previous = first;
    let mut rest = chars.peekable();
    while let Some(ch) = rest.next() {
        let joiner = ch == '\''
            && previous.is_alphanumeric()
            && rest
                .peek()
                .is_some_and(|next| next.is_alphabetic() || *next == '_');
        if !(ch.is_alphanumeric() || ch == '_' || ch == '-' || joiner) {
            return false;
        }
        previous = ch;
    }
    true
}

/// A qualified subrule name is a sequence of ordinary identifier segments.
/// Keep the alias side restricted to `is_simple_subrule_name`: Rakudo rejects
/// a long name on the alias side, while the called rule may be qualified.
fn is_subrule_name(name: &str) -> bool {
    // `<statement:if>`, `<x:foo<b>("c")>`: a name extended by colonpairs.
    let name =
        crate::regex_named_lookup::split_name_colonpairs(name).map_or(name, |(base, _)| base);
    // `<::alpha>`: a name with an empty leading part (#22962).
    let name = name.strip_prefix("::").unwrap_or(name);
    !name.is_empty()
        && crate::qualified::segments(crate::symbol::Symbol::intern(name))
            .iter()
            .all(|seg| is_simple_subrule_name(seg.as_str()))
}

pub fn subrule_alias_inner_source(
    alias: &str,
    name: &str,
    capturing: bool,
    args: &Option<Box<SubruleArgs>>,
) -> String {
    let target = if let Some(text) = args.as_deref().and_then(SubruleArgs::sym_adverb) {
        format!("{}{name}:sym<{text}>", if capturing { "" } else { "." })
    } else if let Some(args) = args.as_deref() {
        let rendered = args.source.clone().or_else(|| {
            args.args
                .iter()
                .map(expression_source)
                .collect::<Option<Vec<_>>>()
                .map(|parts| parts.join(", "))
        });
        format!(
            "{}{}({})",
            if capturing { "" } else { "." },
            name,
            rendered.unwrap_or_default()
        )
    } else {
        format!("{}{}", if capturing { "" } else { "." }, name)
    };
    format!("{alias}={target}")
}

/// Parse the source-level target of a named subrule assertion. The ordinary
/// runtime parser already supports both `<name(args)>` and `<name: args>`;
/// retain the same expression list here so RakuAST can expose the argument
/// tree without changing that execution path.
pub fn parse_subrule_target(source: &str) -> Option<(String, Option<Box<SubruleArgs>>)> {
    let source = source.trim();
    // `<x:sym«a»>` names what `<x:sym<a>>` does.
    let long_name = crate::regex_named_lookup::split_long_name(source);
    let source = match &long_name {
        Some((name, "")) => name.as_str(),
        _ => source,
    };
    if let Some((name, rest)) = long_name.as_ref() {
        let only_sym = crate::regex_named_lookup::split_name_colonpairs(name)
            .is_some_and(|(_, pairs)| matches!(pairs.as_slice(), [pair] if pair.is_sym_word()));
        if rest.is_empty() && !only_sym {
            return Some((name.clone(), None));
        }
        if let Some(args_source) = crate::regex_named_lookup::long_name_args(rest) {
            return subrule_with_args(name, args_source.trim());
        }
    }
    let colon = source.char_indices().find_map(|(index, ch)| {
        if ch != ':' || index > 0 && source[..index].ends_with(':') {
            return None;
        }
        if source[index + ch.len_utf8()..].starts_with(':') {
            return None;
        }
        if crate::regex_named_lookup::colon_extends_name(source, index) {
            return None;
        }
        Some(index)
    });
    if let Some(open) = source.find('(')
        && source.ends_with(')')
        && colon.is_none_or(|colon| open < colon)
    {
        let name = source[..open].trim();
        if !is_subrule_name(name) {
            return None;
        }
        return subrule_with_args(name, source[open + 1..source.len() - 1].trim());
    }

    let Some(colon) = colon else {
        return Some((source.to_string(), None));
    };
    let name = source[..colon].trim();
    if !is_subrule_name(name) {
        return None;
    }
    subrule_with_args(name, source[colon + 1..].trim())
}

/// The call of the rule `name` with the arguments written in `args_source`.
// Cost: O(n) besides the parse of the arguments, n = their length.
fn subrule_with_args(name: &str, args_source: &str) -> Option<(String, Option<Box<SubruleArgs>>)> {
    let args = if args_source.is_empty() {
        Vec::new()
    } else {
        let (rest, args) = crate::parser::parse_regex_call_arg_list(args_source)?;
        if !rest.trim().is_empty() {
            return None;
        }
        args
    };
    Some((
        name.to_string(),
        Some(Box::new(SubruleArgs {
            literal_hash_indices: literal_hash_index_arguments(args_source, &args),
            colonpair_values: colonpair_value_arguments(args_source, &args),
            colonpair_variables: colonpair_variable_arguments(args_source, &args),
            colonpair_trues: colonpair_true_arguments(args_source, &args),
            colonpair_falses: colonpair_false_arguments(args_source, &args),
            args,
            source: Some(args_source.to_string()),
        })),
    ))
}

/// Identify the bounded `%hash<literal>` form after the ordinary expression
/// parser has produced its execution expression. The general AST does not
/// carry this delimiter provenance, so keep it beside regex arguments only.
fn literal_hash_index_arguments(source: &str, args: &[crate::ast::Expr]) -> Vec<bool> {
    let parts = split_top_level_arguments(source);
    args.iter()
        .enumerate()
        .map(|(index, argument)| {
            matches!(
                argument,
                crate::ast::Expr::Index {
                    target,
                    index,
                    is_positional: false, ..
                } if matches!(target.as_ref(), crate::ast::Expr::HashVar(_))
                    && matches!(index.as_ref(), crate::ast::Expr::Literal(value)
                        if matches!(value.view(), crate::ast::LitView::Str(_)))
            ) && parts.get(index).is_some_and(|part| {
                let part = part.trim();
                part.contains('<') && part.ends_with('>')
            })
        })
        .collect()
}

/// Identify the bounded `:name(EXPR)` and `:name{...}` forms after the ordinary
/// expression parser has produced their execution expressions. Colonpairs and
/// bareword `name => EXPR` pairs intentionally share `Expr::Binary`; retain
/// this delimiter provenance beside regex arguments so RakuAST can expose the
/// source-level `ColonPair::Value` node without changing ordinary calls.
fn colonpair_value_arguments(source: &str, args: &[crate::ast::Expr]) -> Vec<bool> {
    let parts = split_top_level_arguments(source);
    args.iter()
        .enumerate()
        .map(|(index, argument)| {
            let is_pair = matches!(
                argument,
                crate::ast::Expr::Binary {
                    left,
                    op: crate::token_kind::TokenKind::FatArrow,
                    ..
                } if matches!(left.as_ref(), crate::ast::Expr::Literal(value)
                    if matches!(value.view(), crate::ast::LitView::Str(_)))
            );
            let is_block = matches!(
                argument,
                crate::ast::Expr::Binary {
                    right,
                    op: crate::token_kind::TokenKind::FatArrow,
                    ..
                } if matches!(
                    right.as_ref(),
                    crate::ast::Expr::AnonSub { is_block: true, .. }
                ) || crate::ast::placeholders::is_implicit_placeholder_block(right)
            );
            let is_hash_composer = matches!(
                argument,
                crate::ast::Expr::Binary {
                    right,
                    op: crate::token_kind::TokenKind::FatArrow,
                    ..
                } if matches!(right.as_ref(), crate::ast::Expr::Hash(..))
            );
            (is_pair || is_block || is_hash_composer)
                && parts.get(index).is_some_and(|part| {
                    let part = part.trim();
                    let Some(name) = part.strip_prefix(':') else {
                        return false;
                    };
                    let (open, close) = if let Some(open) = name.find('(') {
                        if !is_pair {
                            return false;
                        }
                        (open, ')')
                    } else if let Some(open) = name.find('{') {
                        if !is_block && !is_hash_composer {
                            return false;
                        }
                        (open, '}')
                    } else {
                        return false;
                    };
                    name[..open]
                        .chars()
                        .all(|ch| ch.is_alphanumeric() || ch == '_' || ch == '-')
                        && name.ends_with(close)
                })
        })
        .collect()
}

/// Identify the bounded `:$var`/`:@var`/`:%var`/`:&var` forms after the
/// ordinary expression parser has produced their execution-level named pair.
/// The sigil and the leading colon are source provenance that the internal
/// `Binary { FatArrow }` expression intentionally does not retain.
fn colonpair_variable_arguments(source: &str, args: &[crate::ast::Expr]) -> Vec<bool> {
    let parts = split_top_level_arguments(source);
    args.iter()
        .enumerate()
        .map(|(index, argument)| {
            let is_variable_pair = matches!(
                argument,
                crate::ast::Expr::Binary {
                    left,
                    op: crate::token_kind::TokenKind::FatArrow,
                    right, ..
                } if matches!(left.as_ref(), crate::ast::Expr::Literal(value)
                    if matches!(value.view(), crate::ast::LitView::Str(_)))
                    && matches!(
                        right.as_ref(),
                        crate::ast::Expr::Var(_)
                            | crate::ast::Expr::ArrayVar(_)
                            | crate::ast::Expr::HashVar(_)
                            | crate::ast::Expr::CodeVar(_)
                    )
            );
            is_variable_pair
                && parts.get(index).is_some_and(|part| {
                    let part = part.trim();
                    let Some(variable) = part.strip_prefix(':') else {
                        return false;
                    };
                    let Some(sigil) = variable.chars().next() else {
                        return false;
                    };
                    if !matches!(sigil, '$' | '@' | '%' | '&') {
                        return false;
                    }
                    let name = &variable[sigil.len_utf8()..];
                    !name.is_empty()
                        && name
                            .chars()
                            .all(|ch| ch.is_alphanumeric() || matches!(ch, '_' | '-' | '\''))
                })
        })
        .collect()
}

/// Identify the bounded bare `:name` form after the ordinary expression
/// parser has produced its execution-level named pair. The source spelling is
/// retained beside regex arguments so RakuAST can expose the source-level
/// `ColonPair::True` model node without changing ordinary calls.
fn colonpair_true_arguments(source: &str, args: &[crate::ast::Expr]) -> Vec<bool> {
    let parts = split_top_level_arguments(source);
    args.iter()
        .enumerate()
        .map(|(index, argument)| {
            let is_true_pair = matches!(
                argument,
                crate::ast::Expr::Binary {
                    left,
                    op: crate::token_kind::TokenKind::FatArrow,
                    right, ..
                } if matches!(left.as_ref(), crate::ast::Expr::Literal(value)
                    if matches!(value.view(), crate::ast::LitView::Str(_)))
                    && matches!(
                        right.as_ref(),
                        crate::ast::Expr::Literal(value)
                            if matches!(value.view(), crate::ast::LitView::Bool(true))
                    )
            );
            is_true_pair
                && parts.get(index).is_some_and(|part| {
                    let Some(name) = part.trim().strip_prefix(':') else {
                        return false;
                    };
                    !name.is_empty()
                        && name
                            .chars()
                            .all(|ch| ch.is_alphanumeric() || matches!(ch, '_' | '-' | '\''))
                })
        })
        .collect()
}

/// Identify the bounded negated `:!name` form after the ordinary expression
/// parser has produced its execution-level named pair. The source spelling is
/// retained beside regex arguments so RakuAST can expose the source-level
/// `ColonPair::False` model node without changing ordinary calls.
fn colonpair_false_arguments(source: &str, args: &[crate::ast::Expr]) -> Vec<bool> {
    let parts = split_top_level_arguments(source);
    args.iter()
        .enumerate()
        .map(|(index, argument)| {
            let is_false_pair = matches!(
                argument,
                crate::ast::Expr::Binary {
                    left,
                    op: crate::token_kind::TokenKind::FatArrow,
                    right, ..
                } if matches!(left.as_ref(), crate::ast::Expr::Literal(value)
                    if matches!(value.view(), crate::ast::LitView::Str(_)))
                    && matches!(
                        right.as_ref(),
                        crate::ast::Expr::Literal(value)
                            if matches!(value.view(), crate::ast::LitView::Bool(false))
                    )
            );
            is_false_pair
                && parts.get(index).is_some_and(|part| {
                    let Some(name) = part.trim().strip_prefix(":!") else {
                        return false;
                    };
                    !name.is_empty()
                        && name
                            .chars()
                            .all(|ch| ch.is_alphanumeric() || matches!(ch, '_' | '-' | '\''))
                })
        })
        .collect()
}

fn split_top_level_arguments(source: &str) -> Vec<&str> {
    let mut parts = Vec::new();
    let mut start = 0;
    let mut depth = 0usize;
    let mut angle_depth = 0usize;
    let mut quote = None;
    let mut escaped = false;
    for (index, ch) in source.char_indices() {
        if escaped {
            escaped = false;
            continue;
        }
        if ch == '\\' {
            escaped = true;
            continue;
        }
        if let Some(end) = quote {
            if ch == end {
                quote = None;
            }
            continue;
        }
        match ch {
            '\'' | '"' => quote = Some(ch),
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' if depth > 0 => depth -= 1,
            '<' => angle_depth += 1,
            '>' if angle_depth > 0 => angle_depth -= 1,
            ',' if depth == 0 && angle_depth == 0 => {
                parts.push(&source[start..index]);
                start = index + ch.len_utf8();
            }
            _ => {}
        }
    }
    parts.push(&source[start..]);
    parts
}

/// Whether `node` can be the body of a lookaround in the source tree. A
/// superset of [`is_executable_lookaround_body`]: the captures and anchors
/// below exist only for the RakuAST boundary, execution keeps the runtime
/// parser's plan for them.
// Cost: O(n), n = nodes in the body.
fn is_supported_lookaround_body(node: &RegexNode) -> bool {
    match node {
        RegexNode::NamedCapture { regex, .. } => is_supported_lookaround_body(regex),
        RegexNode::CapturingGroup(child)
        | RegexNode::Group(child)
        | RegexNode::WithWhitespace(child) => is_supported_lookaround_body(child),
        RegexNode::Sequence(nodes)
        | RegexNode::Alternation(nodes)
        | RegexNode::SequentialAlternation(nodes) => nodes.iter().all(is_supported_lookaround_body),
        RegexNode::Quantified { atom, quantifier } => {
            is_supported_lookaround_body(atom)
                && quantifier
                    .separator
                    .as_ref()
                    .is_none_or(|separator| is_supported_lookaround_body(&separator.node))
        }
        RegexNode::Lookaround { assertion, .. } | RegexNode::NamedLookaround { assertion, .. } => {
            is_supported_lookaround_body(assertion)
        }
        RegexNode::AnchorBeginningOfString
        | RegexNode::AnchorBeginningOfLine
        | RegexNode::AnchorEndOfString
        | RegexNode::AnchorEndOfLine
        | RegexNode::AnchorLeftWordBoundary
        | RegexNode::AnchorRightWordBoundary
        | RegexNode::MatchFrom
        | RegexNode::MatchTo
        | RegexNode::AssertionPass
        | RegexNode::AssertionFail => true,
        // A construct only the RakuAST boundary reads (`$<x>`, `<?alpha>`):
        // execution keeps the text, which the lowerer's own check declines.
        RegexNode::Extension(_) => true,
        // `<?before [:i 'x']>`: an inline adverb inside the body. Only the
        // RakuAST boundary reads this tree; the matcher keeps the text.
        RegexNode::InternalModifier { .. } => true,
        other => is_executable_lookaround_body(other),
    }
}

/// The lookaround bodies the execution lowerer handles itself (the supported
/// bodies minus the RakuAST-only constructs).
// Cost: O(n), n = nodes in the body.
pub fn is_executable_lookaround_body(node: &RegexNode) -> bool {
    match node {
        RegexNode::Literal(_)
        | RegexNode::Quote(_)
        | RegexNode::CharClass(_)
        | RegexNode::CharClassAssertion(_) => true,
        RegexNode::Sequence(nodes)
        | RegexNode::Alternation(nodes)
        | RegexNode::SequentialAlternation(nodes) => {
            nodes.iter().all(is_executable_lookaround_body)
        }
        RegexNode::Quantified { atom, quantifier } => {
            is_executable_lookaround_body(atom)
                && quantifier
                    .separator
                    .as_ref()
                    .is_none_or(|separator| is_executable_lookaround_body(&separator.node))
        }
        RegexNode::Group(child) | RegexNode::WithWhitespace(child) => {
            is_executable_lookaround_body(child)
        }
        RegexNode::Interpolation { .. }
        | RegexNode::RegexValueInterpolation { .. }
        | RegexNode::ArrayInterpolation { .. }
        | RegexNode::Callable { .. }
        | RegexNode::CodeAssertion { .. }
        | RegexNode::CodeBlock { .. }
        | RegexNode::InterpolatedBlock { .. } => true,
        // A subrule has no execution plan of its own (the matcher keeps its
        // text), so a lookaround over one is a tree only the RakuAST boundary
        // reads, like the constructs of `RegexExtension`.
        RegexNode::Subrule { .. }
        | RegexNode::SubruleAlias { .. }
        | RegexNode::SymbolicSubrule { .. } => true,
        RegexNode::CapturingGroup(_)
        | RegexNode::NamedCapture { .. }
        | RegexNode::ArrayLookaround { .. }
        | RegexNode::AnchorBeginningOfString
        | RegexNode::AnchorBeginningOfLine
        | RegexNode::AnchorEndOfString
        | RegexNode::AnchorEndOfLine
        | RegexNode::AnchorLeftWordBoundary
        | RegexNode::AnchorRightWordBoundary
        | RegexNode::MatchFrom
        | RegexNode::MatchTo
        | RegexNode::AssertionPass
        | RegexNode::AssertionFail
        | RegexNode::InternalModifier { .. }
        | RegexNode::Extension(_) => false,
        RegexNode::Lookaround { assertion, .. } | RegexNode::NamedLookaround { assertion, .. } => {
            is_executable_lookaround_body(assertion)
        }
    }
}

/// The space [`ends_with_whitespace`] says `node` was followed by.
// Cost: O(d), d = depth of the last branch.
fn trailing_space(node: &RegexNode) -> &'static str {
    if ends_with_whitespace(node) { " " } else { "" }
}

/// Whether whitespace was written after the last term of `node`.
// Cost: O(d), d = depth of the last branch.
fn ends_with_whitespace(node: &RegexNode) -> bool {
    match node {
        RegexNode::WithWhitespace(child) if matches!(child.as_ref(), RegexNode::Quantified { quantifier, .. } if quantifier.separator.is_some()) => {
            false
        }
        RegexNode::WithWhitespace(_) => true,
        RegexNode::Sequence(nodes) => nodes.last().is_some_and(ends_with_whitespace),
        RegexNode::Alternation(branches) | RegexNode::SequentialAlternation(branches) => {
            branches.last().is_some_and(ends_with_whitespace)
        }
        RegexNode::Extension(
            RegexExtension::Conjunction(operands) | RegexExtension::SequentialConjunction(operands),
        ) => operands.last().is_some_and(ends_with_whitespace),
        _ => false,
    }
}

fn wrap_last_with_whitespace(nodes: &mut [RegexNode]) {
    // The space after `A ~ B C` is `C`'s: rakudo's tree wraps it inside the
    // `Nested`, not around it.
    if let Some(RegexNode::Extension(RegexExtension::Tilde { expr, .. })) = nodes.last_mut() {
        wrap_node_with_whitespace(expr);
        return;
    }
    // An internal modifier is never wrapped: the whitespace after it is not
    // significant (rakudo's tree shows a bare `InternalModifier`).
    if let Some(last) = nodes.last_mut()
        && !matches!(
            last,
            RegexNode::WithWhitespace(_) | RegexNode::InternalModifier { .. }
        )
    {
        let node = std::mem::replace(last, RegexNode::Sequence(Vec::new()));
        *last = RegexNode::WithWhitespace(Box::new(node));
    }
}

fn wrap_node_with_whitespace(node: &mut RegexNode) {
    if !matches!(node, RegexNode::WithWhitespace(_)) {
        let old = std::mem::replace(node, RegexNode::Sequence(Vec::new()));
        *node = RegexNode::WithWhitespace(Box::new(old));
    }
}
