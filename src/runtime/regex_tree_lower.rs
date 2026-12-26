//! The execution matcher plan of a source regex tree: the bridge from the
//! syntax side's [`RegexTree`] to the runtime regex engine's pattern
//! (ADR-21905 slice 8 keeps the engine in `mutsu`).

use crate::regex_tree::*;


/// Whether a subrule call is the position assertion `<at(EXPR)>`, which the
/// runtime parser builds (it knows whether a grammar has its own `at`).
// Cost: O(n), n = the length of the argument source.
fn is_position_assertion(name: &str, args: &SubruleArgs) -> bool {
    name == "at"
        && args
            .source
            .as_deref()
            .is_some_and(|source| !source.trim().is_empty())
}

/// [`RegexTree`]'s lowering into the runtime matcher plan.
pub(crate) trait RegexTreeLowerExt {
    /// Lower the tree into the execution matcher plan; `None` keeps the
    /// established parser path.
    fn lower_execution(
        &self,
        ratchet: bool,
        ignore_case: bool,
        ignore_mark: bool,
    ) -> Option<crate::regex_syntax::types::RegexPattern>;
}

impl RegexTreeLowerExt for RegexTree {
    /// Lower the supported source tree into the execution matcher plan.
    ///
    /// The runtime parser still owns every construct that needs package state,
    /// type-sensitive interpolation, or code evaluation. This deliberately
    /// small bridge is for the source forms that `parse_static` can prove are
    /// structurally representable; returning `None` keeps other forms on the
    /// established parser path.
    fn lower_execution(
        &self,
        ratchet: bool,
        ignore_case: bool,
        ignore_mark: bool,
    ) -> Option<crate::regex_syntax::types::RegexPattern> {
        fn token(
            atom: crate::regex_syntax::types::RegexAtom,
            quant: crate::regex_syntax::types::RegexQuant,
            ratchet: bool,
        ) -> crate::regex_syntax::types::RegexToken {
            crate::regex_syntax::types::RegexToken {
                atom,
                quant,
                named_capture: None,
                secondary_named_capture: None,
                hash_capture: None,
                force_list_capture: false,
                ratchet,
                frugal: false,
                separator: None,
                from_runtime_interpolation: false,
                subrule_call_capture: false,
                sym_literal_capture: false,
                keeps_backtracking: false,
            }
        }

        fn pattern(
            tokens: Vec<crate::regex_syntax::types::RegexToken>,
            ignore_case: bool,
            ignore_mark: bool,
        ) -> crate::regex_syntax::types::RegexPattern {
            crate::regex_syntax::types::RegexPattern::from_syntax(
                crate::regex_syntax::types::RegexPatternSyntax {
                    tokens,
                    anchor_start: false,
                    anchor_end: false,
                    ignore_case,
                    ignore_mark,
                    exact_mark: false,
                },
            )
        }

        /// A combining mark (or a `\r`, which joins a following `\n`) means the
        /// literal spans a grapheme cluster, and a cluster can straddle two
        /// source-tree nodes (`/क्ष+/` is `Literal("क्")` followed by a
        /// quantified `Literal("ष")`, yet the whole cluster is the atom the
        /// `+` applies to). Only the runtime parser re-joins tokens across
        /// that boundary, so hand such a pattern back to it rather than
        /// lowering it codepoint by codepoint here.
        fn spans_a_grapheme_cluster(text: &str) -> bool {
            text.chars()
                .any(|c| c == '\r' || unicode_normalization::char::is_combining_mark(c))
        }

        fn lower_node(
            node: &RegexNode,
            ratchet: bool,
            ignore_case: bool,
            ignore_mark: bool,
            rule_sigspace: bool,
            root: bool,
            anchor_start: &mut bool,
        ) -> Option<Vec<crate::regex_syntax::types::RegexToken>> {
            match node {
                RegexNode::Literal(text) => {
                    // These characters are syntax in an unquoted runtime
                    // pattern. An escaped spelling is intentionally left to
                    // the established parser because the source tree does
                    // not yet retain whether a literal character was escaped.
                    if text.chars().any(|ch| {
                        matches!(
                            ch,
                            '\u{1}'
                                | '\\'
                                | '#'
                                | '&'
                                | ':'
                                | ';'
                                | '='
                                | '%'
                                | '~'
                                | '{'
                                | '}'
                                | '.'
                                | '^'
                                | '$'
                                | '<'
                                | '>'
                                | '!'
                                | '\''
                                | '"'
                                | '\u{2018}'
                                | '\u{2019}'
                                | '\u{201a}'
                                | '\u{201c}'
                                | '\u{201d}'
                                | '\u{201e}'
                                | '\u{ff62}'
                                | '\u{ff63}'
                                | '\u{00ab}'
                                | '\u{00bb}'
                        )
                    }) {
                        return None;
                    }
                    if spans_a_grapheme_cluster(text) {
                        return None;
                    }
                    Some(
                        text.chars()
                            .map(|ch| {
                                token(
                                    crate::regex_syntax::types::RegexAtom::Literal(ch),
                                    crate::regex_syntax::types::RegexQuant::One,
                                    ratchet,
                                )
                            })
                            .collect(),
                    )
                }
                RegexNode::Quote(text) => {
                    if spans_a_grapheme_cluster(text) {
                        return None;
                    }
                    Some(
                        text.chars()
                            .map(|ch| {
                                token(
                                    crate::regex_syntax::types::RegexAtom::Literal(ch),
                                    crate::regex_syntax::types::RegexQuant::One,
                                    ratchet,
                                )
                            })
                            .collect(),
                    )
                }
                // A modifier switches the mode for the rest of its group,
                // which the runtime parser tracks; keep such a pattern on it.
                RegexNode::InternalModifier { .. } => None,
                // Constructs only the RakuAST boundary models keep the runtime
                // parser's plan.
                RegexNode::Extension(_) => None,
                // The remaining backslash classes lower to exactly the atoms
                // the runtime parser's `\\X` arm builds (ADR-0088 section 78).
                RegexNode::CharClass(CharClassAtom::Backslash { class, negated }) => {
                    use crate::regex_syntax::types::{CharClass, ClassItem, RegexAtom};
                    let set = |item: ClassItem| {
                        RegexAtom::CharClass(CharClass {
                            negated: *negated,
                            items: vec![item],
                        })
                    };
                    let single = |ch: char| {
                        if *negated {
                            RegexAtom::CharClass(CharClass {
                                negated: true,
                                items: vec![ClassItem::Char(ch)],
                            })
                        } else {
                            RegexAtom::Literal(ch)
                        }
                    };
                    let atom = match class {
                        BackslashClass::Digit => set(ClassItem::Digit),
                        BackslashClass::Word => set(ClassItem::Word),
                        BackslashClass::Space => set(ClassItem::Space),
                        BackslashClass::HorizontalSpace => set(ClassItem::HorizSpace),
                        BackslashClass::VerticalSpace => set(ClassItem::VertSpace),
                        BackslashClass::Newline if *negated => RegexAtom::NotNewline,
                        BackslashClass::Newline => RegexAtom::Newline,
                        BackslashClass::Tab => single('\t'),
                        // A bare `\r` may join a following `\n` into one CRLF
                        // grapheme, which only the runtime parser re-merges.
                        BackslashClass::CarriageReturn if !*negated => return None,
                        BackslashClass::CarriageReturn => single('\r'),
                        BackslashClass::Escape => single('\u{001B}'),
                        BackslashClass::FormFeed => single('\u{000C}'),
                        // `\0` (no negated spelling) keeps the runtime parser's
                        // digit-following rule; `\b` is obsolete syntax.
                        BackslashClass::Nul | BackslashClass::BackSpace => return None,
                    };
                    Some(vec![token(
                        atom,
                        crate::regex_syntax::types::RegexQuant::One,
                        ratchet,
                    )])
                }
                // `.` is the runtime parser's `Any` atom.
                RegexNode::CharClass(CharClassAtom::Any) => Some(vec![token(
                    crate::regex_syntax::types::RegexAtom::Any,
                    crate::regex_syntax::types::RegexQuant::One,
                    ratchet,
                )]),
                // The other classes keep the runtime parser's plan.
                RegexNode::CharClass(_) | RegexNode::CharClassAssertion(_) => None,
                RegexNode::AnchorBeginningOfString => {
                    if root {
                        *anchor_start = true;
                        Some(Vec::new())
                    } else {
                        None
                    }
                }
                RegexNode::AnchorBeginningOfLine => Some(vec![token(
                    crate::regex_syntax::types::RegexAtom::StartOfLine,
                    crate::regex_syntax::types::RegexQuant::One,
                    ratchet,
                )]),
                RegexNode::AnchorEndOfString => Some(vec![token(
                    crate::regex_syntax::types::RegexAtom::EndOfString,
                    crate::regex_syntax::types::RegexQuant::One,
                    ratchet,
                )]),
                RegexNode::AnchorLeftWordBoundary => Some(vec![token(
                    crate::regex_syntax::types::RegexAtom::LeftWordBoundary,
                    crate::regex_syntax::types::RegexQuant::One,
                    ratchet,
                )]),
                RegexNode::AnchorRightWordBoundary => Some(vec![token(
                    crate::regex_syntax::types::RegexAtom::RightWordBoundary,
                    crate::regex_syntax::types::RegexQuant::One,
                    ratchet,
                )]),
                // Match markers keep the runtime parser's plan.
                RegexNode::MatchFrom => Some(vec![token(
                    crate::regex_syntax::types::RegexAtom::CaptureStartMarker,
                    crate::regex_syntax::types::RegexQuant::One,
                    ratchet,
                )]),
                RegexNode::MatchTo => Some(vec![token(
                    crate::regex_syntax::types::RegexAtom::CaptureEndMarker,
                    crate::regex_syntax::types::RegexQuant::One,
                    ratchet,
                )]),
                // `<?>`: the null assertion.
                RegexNode::AssertionPass => Some(vec![token(
                    crate::regex_syntax::types::RegexAtom::ZeroWidth,
                    crate::regex_syntax::types::RegexQuant::One,
                    ratchet,
                )]),
                // `<!>` keeps the runtime parser's plan.
                RegexNode::AssertionFail => None,
                RegexNode::AnchorEndOfLine => Some(vec![token(
                    crate::regex_syntax::types::RegexAtom::EndOfLine,
                    crate::regex_syntax::types::RegexQuant::One,
                    ratchet,
                )]),
                RegexNode::Sequence(nodes) => {
                    let mut tokens = Vec::new();
                    for (index, child) in nodes.iter().enumerate() {
                        tokens.extend(lower_node(
                            child,
                            ratchet,
                            ignore_case,
                            ignore_mark,
                            rule_sigspace,
                            root && index == 0,
                            anchor_start,
                        )?);
                        // WithWhitespace marks whitespace after its child.
                        // A final wrapper is the RakuAST model's implicit
                        // declaration boundary, not trailing input to consume.
                        if rule_sigspace
                            && index + 1 < nodes.len()
                            && matches!(child, RegexNode::WithWhitespace(_))
                        {
                            tokens.push(token(
                                crate::regex_syntax::types::RegexAtom::WsRule,
                                crate::regex_syntax::types::RegexQuant::One,
                                ratchet,
                            ));
                        }
                    }
                    Some(tokens)
                }
                RegexNode::Alternation(branches) => {
                    let alternatives = branches
                        .iter()
                        .map(|branch| {
                            lower_node(
                                branch,
                                ratchet,
                                ignore_case,
                                ignore_mark,
                                rule_sigspace,
                                false,
                                anchor_start,
                            )
                            .map(|tokens| pattern(tokens, ignore_case, ignore_mark))
                        })
                        .collect::<Option<Vec<_>>>()?;
                    Some(vec![token(
                        crate::regex_syntax::types::RegexAtom::Alternation(alternatives),
                        crate::regex_syntax::types::RegexQuant::One,
                        ratchet,
                    )])
                }
                RegexNode::SequentialAlternation(branches) => {
                    let alternatives = branches
                        .iter()
                        .map(|branch| {
                            lower_node(
                                branch,
                                ratchet,
                                ignore_case,
                                ignore_mark,
                                rule_sigspace,
                                false,
                                anchor_start,
                            )
                            .map(|tokens| pattern(tokens, ignore_case, ignore_mark))
                        })
                        .collect::<Option<Vec<_>>>()?;
                    Some(vec![token(
                        crate::regex_syntax::types::RegexAtom::SequentialAlternation(alternatives),
                        crate::regex_syntax::types::RegexQuant::One,
                        ratchet,
                    )])
                }
                RegexNode::Group(child) => {
                    let tokens = lower_node(
                        child,
                        ratchet,
                        ignore_case,
                        ignore_mark,
                        rule_sigspace,
                        false,
                        anchor_start,
                    )?;
                    Some(vec![token(
                        crate::regex_syntax::types::RegexAtom::Group(pattern(
                            tokens,
                            ignore_case,
                            ignore_mark,
                        )),
                        crate::regex_syntax::types::RegexQuant::One,
                        ratchet,
                    )])
                }
                RegexNode::CapturingGroup(child) => {
                    let tokens = lower_node(
                        child,
                        ratchet,
                        ignore_case,
                        ignore_mark,
                        rule_sigspace,
                        false,
                        anchor_start,
                    )?;
                    Some(vec![token(
                        crate::regex_syntax::types::RegexAtom::CaptureGroup(pattern(
                            tokens,
                            ignore_case,
                            ignore_mark,
                        )),
                        crate::regex_syntax::types::RegexQuant::One,
                        ratchet,
                    )])
                }
                RegexNode::NamedCapture {
                    name,
                    array,
                    hash,
                    regex,
                } => {
                    // Numeric aliases set the capture counter for their entire
                    // level. The established matcher owns that numbering pass.
                    if !name.is_empty() && name.bytes().all(|c| c.is_ascii_digit()) {
                        return None;
                    }
                    // An aliased negated lookahead can never match; the
                    // runtime parser models that, the tree only carries it.
                    if matches!(regex.as_ref(), RegexNode::Lookaround { negated: true, .. }) {
                        return None;
                    }
                    // A scalar alias around a non-capturing quantified atom
                    // captures the whole run as one Match. This mirrors the
                    // legacy parser's user-alias wrapper; an aliased
                    // CapturingGroup intentionally stays per-iteration, and so
                    // does a capturing lookaround (`$<a>=<after x>?`): it is a
                    // subrule call, so a `?` that skips it must publish neither
                    // name, which a wrapper that always runs could not (#9212).
                    if !*hash
                        && let RegexNode::Quantified { atom, .. } = regex.as_ref()
                        && !matches!(
                            atom.as_ref(),
                            RegexNode::CapturingGroup(_)
                                | RegexNode::NamedLookaround {
                                    capturing: true,
                                    ..
                                }
                        )
                    {
                        let inner = lower_node(
                            regex,
                            ratchet,
                            ignore_case,
                            ignore_mark,
                            rule_sigspace,
                            false,
                            anchor_start,
                        )?;
                        let mut outer = token(
                            crate::regex_syntax::types::RegexAtom::Group(pattern(
                                inner,
                                ignore_case,
                                ignore_mark,
                            )),
                            crate::regex_syntax::types::RegexQuant::One,
                            ratchet,
                        );
                        outer.named_capture = Some(name.clone());
                        outer.force_list_capture =
                            *array && matches!(atom.as_ref(), RegexNode::CapturingGroup(_));
                        return Some(vec![outer]);
                    }
                    let mut tokens = lower_node(
                        regex,
                        ratchet,
                        ignore_case,
                        ignore_mark,
                        rule_sigspace,
                        false,
                        anchor_start,
                    )?;
                    // A quoted literal is ONE atom (`$<k>='run'` captures all of
                    // `run`), but it lowers to a token per character, so the
                    // alias goes on a group around them. (A bare word splits
                    // after its first character, as Rakudo's does.)
                    if !*hash && matches!(regex.as_ref(), RegexNode::Quote(_)) && tokens.len() > 1 {
                        let mut outer = token(
                            crate::regex_syntax::types::RegexAtom::Group(pattern(
                                tokens,
                                ignore_case,
                                ignore_mark,
                            )),
                            crate::regex_syntax::types::RegexQuant::One,
                            ratchet,
                        );
                        outer.named_capture = Some(name.clone());
                        return Some(vec![outer]);
                    }
                    // A literal run lowers to one token per character: the alias
                    // names the whole run (`$<key>='run'` is `run`, not `r`), so it
                    // goes around the run as one group.
                    if tokens.len() > 1 && !*hash && !*array {
                        let mut outer = token(
                            crate::regex_syntax::types::RegexAtom::Group(pattern(
                                tokens,
                                ignore_case,
                                ignore_mark,
                            )),
                            crate::regex_syntax::types::RegexQuant::One,
                            ratchet,
                        );
                        outer.named_capture = Some(name.clone());
                        return Some(vec![outer]);
                    }
                    let first = tokens.first_mut()?;
                    if *hash {
                        first.hash_capture = Some(name.clone());
                        return Some(tokens);
                    }
                    // The aliased atom's own capture (`before` for an aliased
                    // `<before …>`) survives alongside the alias.
                    first.secondary_named_capture = first.named_capture.take();
                    first.named_capture = Some(name.clone());
                    // An aliased subrule call stays a call: a `?` that skips it
                    // publishes neither name (#9212).
                    if first.secondary_named_capture.is_some() {
                        first.subrule_call_capture = true;
                    }
                    first.force_list_capture = *array
                        && match regex.as_ref() {
                            RegexNode::CapturingGroup(_) => true,
                            RegexNode::Quantified { atom, .. } => {
                                matches!(atom.as_ref(), RegexNode::CapturingGroup(_))
                            }
                            _ => false,
                        };
                    Some(tokens)
                }
                RegexNode::Subrule {
                    name,
                    capturing,
                    args: Some(args),
                } if args.sym_adverb().is_none()
                    && !is_position_assertion(name, args) =>
                {
                    let source = args.source.as_deref()?;
                    Some(vec![token(
                        crate::regex_syntax::types::RegexAtom::Named(
                            format!("{}{name}({source})", if *capturing { "" } else { "." }).into(),
                        ),
                        crate::regex_syntax::types::RegexQuant::One,
                        ratchet,
                    )])
                }
                RegexNode::Subrule { .. } => {
                    // Bare and dot-suppressed subrules share spelling with
                    // builtin assertions and grammar-local names. Let the
                    // runtime parser resolve that context-sensitive spelling.
                    None
                }
                // `<x=.at(1)>` is the position assertion under an alias, which
                // the runtime parser builds as it does a bare `<at(1)>`.
                RegexNode::SubruleAlias {
                    name,
                    args: Some(args),
                    ..
                } if is_position_assertion(name, args) => None,
                RegexNode::SubruleAlias {
                    alias,
                    name,
                    capturing,
                    args,
                } => Some(vec![token(
                    crate::regex_syntax::types::RegexAtom::Named(
                        subrule_alias_inner_source(alias, name, *capturing, args).into(),
                    ),
                    crate::regex_syntax::types::RegexQuant::One,
                    ratchet,
                )]),
                RegexNode::Lookaround {
                    assertion,
                    negated,
                    is_behind,
                } => {
                    if !is_executable_lookaround_body(assertion) {
                        return None;
                    }
                    let mut inner_anchor_start = false;
                    let inner_tokens = lower_node(
                        assertion,
                        ratchet,
                        ignore_case,
                        ignore_mark,
                        rule_sigspace,
                        true,
                        &mut inner_anchor_start,
                    )?;
                    let mut inner = pattern(inner_tokens, ignore_case, ignore_mark);
                    inner.anchor_start = inner_anchor_start;
                    Some(vec![token(
                        crate::regex_syntax::types::RegexAtom::Lookaround {
                            pattern: inner,
                            negated: *negated,
                            is_behind: *is_behind,
                        },
                        crate::regex_syntax::types::RegexQuant::One,
                        ratchet,
                    )])
                }
                RegexNode::NamedLookaround {
                    assertion,
                    is_behind,
                    capturing,
                } => {
                    if !is_executable_lookaround_body(assertion) {
                        return None;
                    }
                    let mut inner_anchor_start = false;
                    let inner_tokens = lower_node(
                        assertion,
                        ratchet,
                        ignore_case,
                        ignore_mark,
                        rule_sigspace,
                        true,
                        &mut inner_anchor_start,
                    )?;
                    let mut inner = pattern(inner_tokens, ignore_case, ignore_mark);
                    inner.anchor_start = inner_anchor_start;
                    let mut lookaround = token(
                        crate::regex_syntax::types::RegexAtom::Lookaround {
                            pattern: inner,
                            negated: false,
                            is_behind: *is_behind,
                        },
                        crate::regex_syntax::types::RegexQuant::One,
                        ratchet,
                    );
                    if *capturing {
                        lookaround.named_capture = Some(if *is_behind {
                            "after".to_string()
                        } else {
                            "before".to_string()
                        });
                        lookaround.subrule_call_capture = true;
                    }
                    Some(vec![lookaround])
                }
                // A dynamic `$*x` is resolved through the caller chain, which
                // the match-time `VarInterp` read does not do; the runtime
                // parser keeps it.
                RegexNode::Interpolation { name, .. } if name.starts_with('*') => None,
                RegexNode::Interpolation { name, .. } => Some(vec![token(
                    crate::regex_syntax::types::RegexAtom::VarInterp(name.clone()),
                    crate::regex_syntax::types::RegexQuant::One,
                    ratchet,
                )]),
                RegexNode::ArrayInterpolation { .. }
                | RegexNode::ArrayLookaround { .. }
                | RegexNode::RegexValueInterpolation { .. } => None,
                RegexNode::Callable { .. } | RegexNode::SymbolicSubrule { .. } => None,
                RegexNode::CodeAssertion {
                    code,
                    negated,
                    body,
                } => {
                    crate::regex_syntax::parse_state::note_regex_code_lowered();
                    Some(vec![token(
                        crate::regex_syntax::types::RegexAtom::CodeAssertion {
                            code: code.clone(),
                            negated: *negated,
                            is_assertion: true,
                            body: Some(std::sync::Arc::new(body.clone())),
                            code_cache_id: crate::value::next_instance_id(),
                        },
                        crate::regex_syntax::types::RegexQuant::One,
                        ratchet,
                    )])
                }
                RegexNode::CodeBlock { code, body } => {
                    crate::regex_syntax::parse_state::note_regex_code_lowered();
                    Some(vec![token(
                        crate::regex_syntax::types::RegexAtom::CodeAssertion {
                            code: code.clone(),
                            negated: false,
                            is_assertion: false,
                            body: Some(std::sync::Arc::new(body.clone())),
                            code_cache_id: crate::value::next_instance_id(),
                        },
                        crate::regex_syntax::types::RegexQuant::One,
                        ratchet,
                    )])
                }
                RegexNode::InterpolatedBlock { code, body, .. } => {
                    crate::regex_syntax::parse_state::note_regex_code_lowered();
                    Some(vec![token(
                        crate::regex_syntax::types::RegexAtom::ClosureInterpolation {
                            code: code.clone(),
                            body: Some(std::sync::Arc::new(body.clone())),
                            markless: false,
                        },
                        crate::regex_syntax::types::RegexQuant::One,
                        ratchet,
                    )])
                }
                RegexNode::Quantified { atom, quantifier } => {
                    // A range, a backtracking modifier or a separator keeps
                    // the runtime parser's plan.
                    if quantifier.backtrack.is_some() || quantifier.separator.is_some() {
                        return None;
                    }
                    let quant = match quantifier.kind {
                        QuantifierKind::ZeroOrMore => {
                            crate::regex_syntax::types::RegexQuant::ZeroOrMore
                        }
                        QuantifierKind::OneOrMore => {
                            crate::regex_syntax::types::RegexQuant::OneOrMore
                        }
                        QuantifierKind::ZeroOrOne => {
                            crate::regex_syntax::types::RegexQuant::ZeroOrOne
                        }
                        QuantifierKind::Range { .. } | QuantifierKind::Block(_) => return None,
                    };
                    let mut tokens = lower_node(
                        atom,
                        ratchet,
                        ignore_case,
                        ignore_mark,
                        rule_sigspace,
                        false,
                        anchor_start,
                    )?;
                    if tokens.len() == 1 {
                        tokens[0].quant = quant;
                        return Some(tokens);
                    }
                    Some(vec![token(
                        crate::regex_syntax::types::RegexAtom::Group(pattern(
                            tokens,
                            ignore_case,
                            ignore_mark,
                        )),
                        quant,
                        ratchet,
                    )])
                }
                // `WithWhitespace` is a source/model wrapper for ordinary,
                // token, and regex trees. Rule declaration policy consumes it
                // as `WsRule` between terms in the enclosing sequence.
                RegexNode::WithWhitespace(child) => lower_node(
                    child,
                    ratchet,
                    ignore_case,
                    ignore_mark,
                    rule_sigspace,
                    root,
                    anchor_start,
                ),
            }
        }

        let mut anchor_start = false;
        let tokens = lower_node(
            &self.body,
            ratchet,
            ignore_case,
            ignore_mark,
            self.declaration_kind == Some(RegexDeclKind::Rule),
            true,
            &mut anchor_start,
        )?;
        let mut result = pattern(tokens, ignore_case, ignore_mark);
        result.anchor_start = anchor_start;
        Some(result)
    }
}
