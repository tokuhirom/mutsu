//! Whether matching a regex tree can run user code.

use super::{CharClassElement, QuantifierKind, RegexNode, RegexTree};

impl RegexTree {
    /// Whether matching this tree can never run user code: it is built only
    /// from literals, character classes, anchors, groups, captures, plain
    /// quantifiers and internal modifiers. A code block, a code assertion, a
    /// `** { }` count, a subrule (which may name a user regex), an
    /// interpolation (whose value may be a Regex with code) or any construct
    /// not listed answers `false`.
    ///
    /// Nothing such a tree matches can observe the topic, so a `~~` over it
    /// need not topicalize the subject (`vm_smartmatch_pure_regex.rs`).
    // Cost: O(n), n = nodes of the tree.
    pub fn runs_no_user_code(&self) -> bool {
        node_runs_no_user_code(&self.body)
    }
}

// Cost: O(n), n = nodes under `node`.
fn node_runs_no_user_code(node: &RegexNode) -> bool {
    match node {
        RegexNode::Literal(_)
        | RegexNode::Quote(_)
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
        | RegexNode::InternalModifier { .. } => true,
        // `<+name>` may name a user regex, as a subrule does.
        RegexNode::CharClassAssertion(elements) => elements
            .iter()
            .all(|e| !matches!(e, CharClassElement::Rule { .. })),
        RegexNode::Sequence(nodes)
        | RegexNode::Alternation(nodes)
        | RegexNode::SequentialAlternation(nodes) => nodes.iter().all(node_runs_no_user_code),
        RegexNode::Group(inner)
        | RegexNode::CapturingGroup(inner)
        | RegexNode::WithWhitespace(inner)
        | RegexNode::NamedCapture { regex: inner, .. } => node_runs_no_user_code(inner),
        RegexNode::Quantified { atom, quantifier } => {
            quantifier.separator.is_none()
                && !matches!(quantifier.kind, QuantifierKind::Block(_))
                && node_runs_no_user_code(atom)
        }
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn runs_none(src: &str) -> bool {
        RegexTree::parse_static(src, false)
            .expect("parses")
            .runs_no_user_code()
    }

    #[test]
    fn static_patterns_run_no_code() {
        assert!(runs_none(" 'code=' \\d+ "));
        assert!(runs_none(" ^ \\d ** 4 '-' \\d\\d "));
        assert!(runs_none(" 'level=' [ 'debug' | 'info' ] "));
        assert!(runs_none(" <[a..z]>+ '-' (\\d+) $ "));
    }

    #[test]
    fn code_subrules_and_interpolation_may_run_code() {
        assert!(!runs_none(" a { say 1 } "));
        assert!(!runs_none(" a <?{ True }> "));
        assert!(!runs_none(" <ident> "));
        assert!(!runs_none(" <[a..z] + ident> "));
        assert!(!runs_none(" $x "));
        assert!(!runs_none(" <$rx> "));
        assert!(!runs_none(" a ** { 2 } "));
    }
}
