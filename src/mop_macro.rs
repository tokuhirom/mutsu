//! The MOP macros (ADR-22082): `.WHAT`, `.HOW`, `.WHO`, `.WHERE`, `.VAR`,
//! `.REPR` and `.DEFINITE`.
//!
//! Rakudo compiles an identifier, modifier-free, argument-less `EXPR.NAME` of
//! these names to a dedicated op (`RakuAST::Call::Method.IMPL-SPECIAL-OP`), so
//! the call never reaches method dispatch and a user `method WHAT` is not
//! consulted. Arguments are `X::Syntax::Argument::MOPMacro` at compile time
//! and a `.?` / `.+` / `.*` dispatcher is a compile-time error. A quoted or
//! dynamic name (`."WHAT"()`, `."$n"()`) is an ordinary method call.
//!
//! `WHY` and `WHICH` are not macros: they are ordinary `Mu` methods.

/// Which MOP macro an [`crate::opcode::OpCode::MopMacro`] answers. A closed
/// set, so the op's handler tests no method name.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub(crate) enum MopMacroKind {
    What,
    How,
    Who,
    Where,
    Var,
    Repr,
    Definite,
}

impl MopMacroKind {
    /// The macro an identifier method name spells, if it spells one.
    // Cost: O(1).
    pub(crate) fn from_name(name: &str) -> Option<Self> {
        Some(match name {
            "WHAT" => Self::What,
            "HOW" => Self::How,
            "WHO" => Self::Who,
            "WHERE" => Self::Where,
            "VAR" => Self::Var,
            "REPR" => Self::Repr,
            "DEFINITE" => Self::Definite,
            _ => return None,
        })
    }

    /// The method name the macro is spelled as.
    // Cost: O(1).
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::What => "WHAT",
            Self::How => "HOW",
            Self::Who => "WHO",
            Self::Where => "WHERE",
            Self::Var => "VAR",
            Self::Repr => "REPR",
            Self::Definite => "DEFINITE",
        }
    }
}
