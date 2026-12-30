//! Constructs of the source-level regex tree that no execution plan reads.
//!
//! A pattern runs from its *text* (the matcher parses it again), so the tree
//! exists for the RakuAST boundary and for rebuilding that text. These
//! constructs are only that: the tree models them, [`RegexNode::to_source`]
//! spells them again, and the execution lowering always declines a pattern
//! holding one, so the matcher keeps the text path it always had. Keeping them
//! in one enum means a new construct of this kind is a variant here and its
//! RakuAST conversion, not an arm in every traversal of the tree.
//!
//! Measured on rakudo 2026.09:
//!
//! ```text
//! <?alpha>   Assertion::Lookahead(assertion => Assertion::Named(alpha, capturing => True))
//! <!ww>      the same with negated => True
//! <?[x]>     Assertion::Lookahead(assertion => Assertion::CharClass(...))
//! < a b >    Regex::Quote(QuotedString(processors => ("words",), segments => (" a b ",)))
//! A ~ B C    Sequence(A, Nested(B, C))
//! :my $x = 1;  Regex::Statement(Statement::Expression(VarDeclaration::Simple(...)))
//! $<name>    Regex::BackReference::Named("name")
//! $0         Regex::BackReference::Positional(0)
//! <~~>       Assertion::Recurse
//! a:!        BacktrackModifiedAtom(atom => ..., backtrack => Backtrack::Greedy)
//! "x $y z"   Regex::Quote(QuotedString(segments => (StrLiteral, Var::Lexical, StrLiteral)))
//! a & b      Regex::Conjunction(a, b)           a && b   Regex::SequentialConjunction(a, b)
//! $(1+1)     Regex::Interpolation(sequential => False,
//!                                 var => Contextualizer::Item(StatementSequence(...)))
//! $^a        Regex::Interpolation(var => VarDeclaration::Placeholder::Positional("$a"))
//! @$ref      Regex::Interpolation(sequential => False,
//!                                 var => Contextualizer::List(Var::Lexical("$ref")))
//! <rx=$r>    Assertion::Alias(name => "rx", assertion => Assertion::InterpolatedVar(...))
//! ```

use super::{RegexBacktrack, RegexNode, RegexTree};
use crate::ast::{Expr, Stmt};

/// Code a construct runs: its spelling and the statements parsed from it.
/// Boxed in the variants that hold it so a [`RegexNode`] stays as small as the
/// code block it was before these constructs were modelled.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct RegexCode {
    pub code: String,
    pub body: Vec<Stmt>,
}

/// See the module documentation.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum RegexExtension {
    /// `<?name>`, `<!name>`, `<?.name>`, `<?name(args)>`, `<?[x]>`: a
    /// lookahead over a named assertion or a character class.
    Lookahead {
        negated: bool,
        assertion: Box<RegexNode>,
    },
    /// `< a b >`: a word list, as written between the brackets.
    Words(String),
    /// `A ~ goal expr`: `expr` must match, and `goal` must follow it. `A`
    /// stays the preceding term of the sequence.
    Tilde {
        goal: Box<RegexNode>,
        expr: Box<RegexNode>,
    },
    /// `:my $x = 1;`, `:temp @*x;`: a statement run during the match, as
    /// written (without the leading `:` and the closing `;`).
    Statement(Box<RegexCode>),
    /// `$<name>`: match what the capture `name` matched.
    BackReferenceNamed(String),
    /// `$0`: match what the numbered capture matched.
    BackReferencePositional(u32),
    /// `<~~>`: match the enclosing regex again.
    Recurse,
    /// `a:`, `a:!`, `a:?`: an atom with its own backtracking control.
    BacktrackModified {
        atom: Box<RegexNode>,
        backtrack: RegexBacktrack,
    },
    /// `"x $y z"`: a double-quoted term that interpolates. `source` is the body
    /// as written; `expr` is what the `qq` parser makes of it.
    InterpolatedQuote { source: String, expr: Box<Expr> },
    /// `a & b`: every operand must match the same text.
    Conjunction(Vec<RegexNode>),
    /// `a && b`: the operands are tried in order.
    SequentialConjunction(Vec<RegexNode>),
    /// `$(EXPR)`, `@(EXPR)`, `%(EXPR)`: an interpolated expression, as written
    /// (without the sigil and the parentheses).
    ContextualizedInterpolation {
        sigil: char,
        sequential: bool,
        /// The assertion spelling `<$(EXPR)>` / `<@(EXPR)>`, which reads a
        /// string result as regex source (`Assertion::InterpolatedVar`), as
        /// against the bare atom, which matches it literally.
        assertion: bool,
        code: Box<RegexCode>,
        /// The variable was written without the parentheses: `$.x`, `@^w`,
        /// `<$^w>`. `code` is the variable itself.
        #[serde(default)]
        bare: bool,
    },
    /// `$^a`: a placeholder parameter of the enclosing block, interpolated.
    Placeholder { name: String, sequential: bool },
    /// `$'x'` / `$"x"`: an anonymous scalar interpolation before a quote.
    AnonymousInterpolation { sequential: bool },
    /// `@$ref`: a variable interpolated in the context its sigil names.
    ContextualizedVariable {
        sigil: char,
        name: String,
        sequential: bool,
        /// The assertion spelling `<@$ref>`, which reads the strings in it as
        /// regex source.
        #[serde(default)]
        assertion: bool,
    },
    /// `<rx=$r>`, `<foo=[bao]>`: an alias over an assertion that is not a
    /// subrule call.
    Alias {
        alias: String,
        assertion: Box<RegexNode>,
    },
    /// `$name=ATOM`: an alias to a variable rather than to a capture. Rakudo
    /// 2026.09 parses it and keeps only the interpolation of `$name`.
    VariableAlias {
        name: String,
        sequential: bool,
        /// `@name=ATOM`: the alias of an array interpolation.
        #[serde(default)]
        array: bool,
        /// Whitespace written before and after the `=` (`$name = ATOM`).
        #[serde(default)]
        gaps: Option<Box<(String, String)>>,
        regex: Box<RegexNode>,
    },
    /// `:dba('name')`: the description of the enclosing group for an error
    /// message. Matching ignores it.
    Dba(String),
    /// `<name regex>`: a named assertion with a regex argument rather than
    /// an ordinary parenthesized or colon argument list.
    NamedRegexArg {
        name: String,
        regex_arg: Box<RegexNode>,
    },
}

impl RegexExtension {
    /// The regex nodes nested in this construct.
    // Cost: O(k), k = number of nested nodes.
    pub fn children(&self) -> Vec<&RegexNode> {
        match self {
            Self::Lookahead { assertion, .. } | Self::Alias { assertion, .. } => vec![assertion],
            Self::NamedRegexArg { regex_arg, .. } => vec![regex_arg],
            Self::VariableAlias { regex, .. } => vec![regex],
            Self::BacktrackModified { atom, .. } => vec![atom],
            Self::Tilde { goal, expr } => vec![goal, expr],
            Self::Conjunction(operands) | Self::SequentialConjunction(operands) => {
                operands.iter().collect()
            }
            Self::Words(_)
            | Self::Statement(_)
            | Self::BackReferenceNamed(_)
            | Self::BackReferencePositional(_)
            | Self::Recurse
            | Self::Dba(_)
            | Self::InterpolatedQuote { .. }
            | Self::ContextualizedInterpolation { .. }
            | Self::ContextualizedVariable { .. }
            | Self::Placeholder { .. }
            | Self::AnonymousInterpolation { .. } => Vec::new(),
        }
    }

    /// [`Self::children`], mutably.
    // Cost: O(k), k = number of nested nodes.
    pub fn children_mut(&mut self) -> Vec<&mut RegexNode> {
        match self {
            Self::Lookahead { assertion, .. } | Self::Alias { assertion, .. } => vec![assertion],
            Self::NamedRegexArg { regex_arg, .. } => vec![regex_arg],
            Self::VariableAlias { regex, .. } => vec![regex],
            Self::BacktrackModified { atom, .. } => vec![atom],
            Self::Tilde { goal, expr } => vec![goal, expr],
            Self::Conjunction(operands) | Self::SequentialConjunction(operands) => {
                operands.iter_mut().collect()
            }
            Self::Words(_)
            | Self::Statement(_)
            | Self::BackReferenceNamed(_)
            | Self::BackReferencePositional(_)
            | Self::Recurse
            | Self::Dba(_)
            | Self::InterpolatedQuote { .. }
            | Self::ContextualizedInterpolation { .. }
            | Self::ContextualizedVariable { .. }
            | Self::Placeholder { .. }
            | Self::AnonymousInterpolation { .. } => Vec::new(),
        }
    }

    /// The expression the construct interpolates.
    // Cost: O(1).
    pub fn interpolation(&self) -> Option<(&str, &Expr)> {
        match self {
            Self::InterpolatedQuote { source, expr } => Some((source, expr)),
            _ => None,
        }
    }

    /// [`Self::interpolation`], with the expression mutable.
    // Cost: O(1).
    pub fn interpolation_mut(&mut self) -> Option<&mut Expr> {
        match self {
            Self::InterpolatedQuote { expr, .. } => Some(expr),
            _ => None,
        }
    }

    /// The code the construct runs, and its source.
    // Cost: O(1).
    pub fn code(&self) -> Option<(&str, &[Stmt])> {
        match self {
            Self::Statement(code) | Self::ContextualizedInterpolation { code, .. } => {
                Some((&code.code, &code.body))
            }
            _ => None,
        }
    }

    /// [`Self::code`], with its statements mutable.
    // Cost: O(1).
    pub fn code_mut(&mut self) -> Option<(&str, &mut Vec<Stmt>)> {
        match self {
            Self::Statement(code) | Self::ContextualizedInterpolation { code, .. } => {
                Some((&code.code, &mut code.body))
            }
            _ => None,
        }
    }

    /// The regex source of the construct.
    // Cost: O(n), n = size of the construct.
    pub(super) fn to_source(&self) -> String {
        match self {
            Self::Dba(name) => format!(
                ":dba('{}')",
                name.replace('\\', "\\\\").replace('\'', "\\'")
            ),
            // `<?|b>` / `<!|b>`: a lookahead over a boundary that always
            // holds passes or fails outright.
            Self::Lookahead { negated, assertion }
                if matches!(**assertion, RegexNode::AssertionPass) =>
            {
                if *negated { "<!>" } else { "<?>" }.to_string()
            }
            Self::Lookahead { negated, assertion } => {
                let marker = if *negated { '!' } else { '?' };
                let inner = assertion.to_source();
                format!("<{marker}{}", inner.strip_prefix('<').unwrap_or(&inner))
            }
            Self::Words(text) => format!("<{text}>"),
            // The space after `expr` is written here, not left to the sequence:
            // it separates `expr` from `goal`, so a rule must match whitespace
            // there.
            Self::Tilde { goal, expr } => {
                let space = |node: &RegexNode| {
                    if matches!(node, RegexNode::WithWhitespace(_)) {
                        " "
                    } else {
                        ""
                    }
                };
                format!(
                    "~ {}{}{}{}",
                    goal.to_source(),
                    space(goal),
                    expr.to_source(),
                    space(expr)
                )
            }
            Self::Statement(code) => format!(":{};", code.code),
            Self::BackReferenceNamed(name) => format!("$<{name}>"),
            Self::BackReferencePositional(index) => format!("${index}"),
            Self::Recurse => "<~~>".to_string(),
            Self::BacktrackModified { atom, backtrack } => {
                format!("{}:{}", atom.to_source(), backtrack.modifier_suffix())
            }
            Self::InterpolatedQuote { source, .. } => format!("\"{source}\""),
            Self::Conjunction(operands) => join_operands(operands, "&"),
            Self::SequentialConjunction(operands) => join_operands(operands, "&&"),
            Self::ContextualizedInterpolation {
                sigil,
                code,
                assertion,
                ..
            } => {
                if *assertion {
                    format!("<{sigil}({})>", code.code)
                } else {
                    format!("{sigil}({})", code.code)
                }
            }
            Self::ContextualizedVariable {
                sigil,
                name,
                assertion,
                ..
            } => {
                if *assertion {
                    format!("<{sigil}${name}>")
                } else {
                    format!("{sigil}${name}")
                }
            }
            Self::Placeholder { name, .. } => format!("$^{name}"),
            Self::AnonymousInterpolation { .. } => "$".to_string(),
            Self::Alias { alias, assertion } => {
                let inner = assertion.to_source();
                format!("<{alias}={}", inner.strip_prefix('<').unwrap_or(&inner))
            }
            Self::NamedRegexArg { name, regex_arg } => {
                format!("<{name} {}>", regex_arg.to_source())
            }
            Self::VariableAlias {
                name,
                array,
                regex,
                gaps,
                ..
            } => {
                let (before, after) = gaps.as_deref().map_or(("", ""), |g| (&g.0[..], &g.1[..]));
                format!(
                    "{}{name}{before}={after}{}",
                    if *array { '@' } else { '$' },
                    regex.to_source()
                )
            }
        }
    }
}

impl RegexTree {
    /// Whether the tree holds a [`RegexExtension`] anywhere. Execution never
    /// reads one, so a value carrying such a tree runs exactly as one with no
    /// tree at all did: from its text, through the entry point that also runs
    /// a declarative prefix (`:constant $x = 1;`) and ranks an anchored
    /// subrule.
    // Cost: O(n), n = number of nodes in the tree.
    pub fn holds_extension(&self) -> bool {
        holds_extension(&self.body)
    }
}

// Cost: O(n), n = number of nodes below `node`.
fn holds_extension(node: &RegexNode) -> bool {
    match node {
        RegexNode::Extension(_) => true,
        RegexNode::Sequence(nodes)
        | RegexNode::Alternation(nodes)
        | RegexNode::SequentialAlternation(nodes) => nodes.iter().any(holds_extension),
        RegexNode::Quantified { atom, quantifier } => {
            holds_extension(atom)
                || quantifier
                    .separator
                    .as_ref()
                    .is_some_and(|separator| holds_extension(&separator.node))
        }
        RegexNode::Group(child)
        | RegexNode::CapturingGroup(child)
        | RegexNode::WithWhitespace(child) => holds_extension(child),
        RegexNode::NamedCapture { regex, .. } => holds_extension(regex),
        RegexNode::Lookaround { assertion, .. } | RegexNode::NamedLookaround { assertion, .. } => {
            holds_extension(assertion)
        }
        RegexNode::Literal(_)
        | RegexNode::Quote(_)
        | RegexNode::Interpolation { .. }
        | RegexNode::RegexValueInterpolation { .. }
        | RegexNode::ArrayInterpolation { .. }
        | RegexNode::ArrayLookaround { .. }
        | RegexNode::Callable { .. }
        | RegexNode::SymbolicSubrule { .. }
        | RegexNode::CodeAssertion { .. }
        | RegexNode::CodeBlock { .. }
        | RegexNode::InterpolatedBlock { .. }
        | RegexNode::Subrule { .. }
        | RegexNode::SubruleAlias { .. }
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
        | RegexNode::CharClass(_)
        | RegexNode::CharClassAssertion(_)
        | RegexNode::InternalModifier { .. } => false,
    }
}

/// `operands` joined by `operator`, with the space a `WithWhitespace` operand
/// leaves before it (the same layout the tree gives `|`).
// Cost: O(n), n = size of the operands.
fn join_operands(operands: &[RegexNode], operator: &str) -> String {
    let mut source = String::new();
    for (index, operand) in operands.iter().enumerate() {
        if index > 0 {
            if super::has_whitespace_after(&operands[index - 1]) {
                source.push(' ');
            }
            source.push_str(operator);
        }
        let text = operand.to_source();
        // `a & b`: without the blank it is the code variable `&b`.
        let names = |c: char| c.is_alphabetic() || matches!(c, '_' | '.' | '*' | '?');
        if index > 0 && text.starts_with(names) {
            source.push(' ');
        }
        source.push_str(&text);
    }
    source
}
