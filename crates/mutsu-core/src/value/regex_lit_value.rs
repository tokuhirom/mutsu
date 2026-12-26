//! The runtime side of a parsed regex literal ([`RegexLit`]): the code
//! object it stands for (ADR-21905 slice 6b).

use crate::ast::regex_lit::{RegexLit, RegexLitAdverbs, RegexLitKind};
use crate::value::{RegexAdverbs, Value};
use std::sync::Arc;

/// The runtime side of [`RegexLit`] (ADR-21905 slice 8: the syntax crate
/// cannot carry these inherent methods).
pub trait RegexLitValueExt: Sized {
    fn to_value(&self) -> Value;
    fn to_value_with_tree(&self, tree: &crate::regex_tree::RegexTree) -> Value;
}

impl RegexLitValueExt for RegexLit {
    /// The regex value this literal stands for. Every call builds a payload
    /// of its own, as the literal's evaluation does; the pattern and the tree
    /// stay shared with the literal.
    // Cost: O(1) (shared handles; one or two allocations), and O(n + p) for a
    // named rule, n = its name, p = its pattern.
    fn to_value(&self) -> Value {
        // The `<sym>` of a named rule is what its name says.
        if let Some(name) = self.name()
            && let Some(pattern) = crate::regex_sym::instantiate_sym(name.as_str(), self.pattern())
            && pattern != self.pattern()
        {
            return self.clone().with_pattern(pattern).to_value();
        }
        let value = match self.kind() {
            RegexLitKind::Plain => Value::regex_closure(
                Arc::clone(self.pattern_arc()),
                None,
                None,
                self.source_tree_arc().cloned(),
                None,
                self.declared_source_arc().cloned(),
            ),
            RegexLitKind::Code { signature } => Value::regex_closure(
                Arc::clone(self.pattern_arc()),
                None,
                signature.clone(),
                self.source_tree_arc().cloned(),
                None,
                self.declared_source_arc().cloned(),
            ),
            RegexLitKind::Adverbs(adverbs) => {
                Value::regex_with_adverbs(regex_adverbs(self.pattern_arc(), adverbs, self))
            }
        };
        if let Some(name) = self.name() {
            value.set_regex_name(name);
        }
        value
    }

    /// [`RegexLit::to_value`] for a literal whose node also carries `tree`.
    /// The node's tree wins: the walks that rewrite a regex's code (phaser
    /// lifting, finalization) edit the node's copy.
    // Cost: O(|tree|), the tree is cloned into the value.
    fn to_value_with_tree(&self, tree: &crate::regex_tree::RegexTree) -> Value {
        self.with_source_tree(tree.clone()).to_value()
    }
}

fn regex_adverbs(pattern: &Arc<String>, a: &RegexLitAdverbs, lit: &RegexLit) -> RegexAdverbs {
    RegexAdverbs {
        pattern: Arc::clone(pattern),
        global: a.global,
        exhaustive: a.exhaustive,
        overlap: a.overlap,
        // `:x` and `:nth` are expressions the compiler evaluates where the
        // match runs and patches on (`Expr::MatchRegexDynamicAdverbs`).
        repeat: None,
        nth: None,
        pos: a.pos,
        pos_value: a.pos_value,
        continue_: a.continue_,
        continue_value: a.continue_value,
        ignore_case: a.ignore_case,
        sigspace: a.sigspace,
        samecase: a.samecase,
        samespace: a.samespace,
        source_adverbs: a.source_adverbs.clone(),
        display_pattern: a.display_pattern.clone(),
        // Filled in at load time by `OpCode::LoadRegexClosure` when the
        // pattern embeds code; a parsed literal never carries a scope.
        captured: None,
        topic: None,
        source_tree: lit.source_tree_arc().cloned(),
        id: Default::default(),
        name: Default::default(),
    }
}

impl From<RegexLit> for Value {
    #[inline]
    fn from(lit: RegexLit) -> Self {
        lit.to_value()
    }
}
