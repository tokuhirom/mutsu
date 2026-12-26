use super::*;

/// The set operators that have an `OP=` spelling, in the order they are tried:
/// the operator, the assignment operator, and the token.
pub const SET_COMPOUND_OPS: [(&str, &str, TokenKind); 12] = [
    ("(|)", "(|)=", TokenKind::SetUnion),
    ("(&)", "(&)=", TokenKind::SetIntersect),
    ("(.)", "(.)=", TokenKind::SetMultiply),
    ("(-)", "(-)=", TokenKind::SetDiff),
    ("(^)", "(^)=", TokenKind::SetSymDiff),
    ("(+)", "(+)=", TokenKind::SetAddition),
    ("\u{228E}", "\u{228E}=", TokenKind::SetAddition),
    ("\u{222A}", "\u{222A}=", TokenKind::SetUnion),
    ("\u{2229}", "\u{2229}=", TokenKind::SetIntersect),
    ("\u{228D}", "\u{228D}=", TokenKind::SetMultiply),
    ("\u{2216}", "\u{2216}=", TokenKind::SetDiff),
    ("\u{2296}", "\u{2296}=", TokenKind::SetSymDiff),
];

/// The set operator written `spelling` (`(|)`, `\u{222A}`, ...), without its `=`.
// Cost: O(1).
pub fn set_op_from_spelling(spelling: &str) -> Option<TokenKind> {
    SetAssignOp::from_spelling(spelling).map(SetAssignOp::token_kind)
}

/// A set operator of [`SET_COMPOUND_OPS`], by its place there.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SetAssignOp(usize);

impl SetAssignOp {
    // Cost: O(1).
    pub fn from_spelling(spelling: &str) -> Option<Self> {
        SET_COMPOUND_OPS
            .iter()
            .position(|(candidate, ..)| *candidate == spelling)
            .map(Self)
    }

    /// The assignment operator as written: `(|)=`.
    // Cost: O(1).
    pub fn symbol(self) -> &'static str {
        SET_COMPOUND_OPS[self.0].1
    }

    /// The operator without its `=`. The Unicode spelling keeps its own token,
    /// which the operator's routine name is made of.
    // Cost: O(1).
    pub fn token_kind(self) -> TokenKind {
        let (spelling, _, tok) = &SET_COMPOUND_OPS[self.0];
        if spelling.is_ascii() {
            tok.clone()
        } else {
            TokenKind::Ident(spelling.to_string())
        }
    }
}
