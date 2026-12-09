//! The `Grammar` parse row a call selected (ADR-11276 §9.222).
//!
//! `Grammar` declares `parse`, `subparse` and `parsefile`
//! (`builtins/method_table/ctors_mop/grammar.rs`), and the three share one
//! implementation (`Interpreter::dispatch_package_parse`). The row passes its
//! [`GrammarParse`] to it, so the implementation never reads the method name
//! again, and the places that ask "is this one of `Grammar`'s parse methods?"
//! ask [`GrammarParse::of`] instead of spelling the names.

/// One of `Grammar`'s parse rows.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum GrammarParse {
    Parse,
    Subparse,
    Parsefile,
}

impl GrammarParse {
    const ALL: [GrammarParse; 3] = [Self::Parse, Self::Subparse, Self::Parsefile];

    /// The method's name.
    // Cost: O(1).
    pub(crate) const fn name(self) -> &'static str {
        match self {
            Self::Parse => "parse",
            Self::Subparse => "subparse",
            Self::Parsefile => "parsefile",
        }
    }

    /// The parse row named `method`, if it is one.
    // Cost: O(1): three fixed names.
    pub(crate) fn of(method: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|op| op.name() == method)
    }

    /// Whether the match must cover the whole text (`parse`, `parsefile`),
    /// not only a prefix of it (`subparse`).
    // Cost: O(1).
    pub(crate) fn is_full(self) -> bool {
        !matches!(self, Self::Subparse)
    }

    /// Whether the first argument names a file whose contents are parsed.
    // Cost: O(1).
    pub(crate) fn reads_file(self) -> bool {
        matches!(self, Self::Parsefile)
    }
}
