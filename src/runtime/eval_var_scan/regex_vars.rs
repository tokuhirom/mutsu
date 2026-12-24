//! The variables a regex uses (`/$x @y {$z}/`) and declares (`:my $x = 1;`).

use super::*;
use crate::ast_visit::walk_regex_node;
use crate::regex_tree::{QuantifierKind, RegexExtension};

impl UndeclaredVars<'_> {
    /// Judges the variables `node` interpolates and those its code uses; a
    /// `:my` declares into the scope the regex is written in, a code block has
    /// a scope of its own.
    // Cost: O(n * d), n = size of the regex tree, d = depth of the scope stack.
    pub(super) fn regex_node<'ast>(&mut self, node: &'ast RegexNode)
    where
        Self: Visit<'ast>,
    {
        match node {
            RegexNode::Interpolation { name, .. } => self.check_var(&Expr::Var(name.clone())),
            RegexNode::ArrayInterpolation { name, .. } | RegexNode::ArrayLookaround { name, .. } => {
                self.check_var(&Expr::ArrayVar(name.clone()));
            }
            RegexNode::RegexValueInterpolation { name, sigil, .. } => {
                self.check_var(&match sigil {
                    '@' => Expr::ArrayVar(name.clone()),
                    '%' => Expr::HashVar(name.clone()),
                    _ => Expr::Var(name.clone()),
                });
            }
            RegexNode::Extension(RegexExtension::Statement(_)) => {
                self.judging(true, |v| walk_regex_node(v, node));
            }
            RegexNode::CodeAssertion { .. }
            | RegexNode::CodeBlock { .. }
            | RegexNode::InterpolatedBlock { .. } => {
                self.in_scope(|v| v.judging(true, |v| walk_regex_node(v, node)));
            }
            RegexNode::Quantified { atom, quantifier } => {
                self.visit_regex_node(atom);
                if let QuantifierKind::Block(code) = &quantifier.kind {
                    self.in_scope(|v| v.judging(true, |v| v.visit_stmts(&code.body)));
                }
                if let Some(separator) = &quantifier.separator {
                    self.visit_regex_node(&separator.node);
                }
            }
            _ => walk_regex_node(self, node),
        }
    }
}
