//! Why an instruction looks a name up while the program runs (ADR-23781 D2).
//!
//! The compiler is meant to resolve a name once, to a place. An instruction
//! that carries a name instead says here why it does. The compiler's resolver
//! (`mutsu-compiler`, `compiler/resolve.rs`) is the only code that builds such
//! an instruction; `scripts/check-by-name-ops.sh` refuses any other site.

/// The reason a by-name instruction exists.
///
/// Some reasons are permanent: only the run time can answer. Each of the
/// others names one gap in the compiler, and is deleted together with its last
/// use when the gap is closed.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, bincode::Encode, bincode::Decode)]
pub enum ByNameReason {
    // Permanent.
    /// `$*x`: found through the callers.
    Dynamic,
    /// `$OUTER::x`, `$CALLER::x`, `$MY::x`: a pseudo-package read by name.
    PseudoPackage,
    /// A lexical that no scope of an `EVAL`ed unit declares: it belongs to the
    /// code around the `EVAL`, which is not compiled together with the unit.
    OutsideEval,

    // Gaps.
    /// A lexical that a scope of an enclosing frame declares. The frame has no
    /// index for it yet.
    EnclosingLexical,
    /// A lexical that a scope of this very frame declares, without a slot.
    SlotlessLexical,
    /// A lexical in a chunk compiled on its own, away from the scopes it is
    /// written in, which may declare it.
    DetachedLexical,
    /// A lexical that no scope in view declares.
    Undeclared,
    /// `$Pkg::x`, or an `our` name stored under its package-qualified key.
    PackageVariable,
    /// `$_`, `$/`, `$!`: a routine's own variables that have no slot here.
    RoutineVariable,
    /// `$?CLASS`, `$?ROLE`, `$?FILE`: a compile-time variable the compiler did
    /// not know the value of.
    CompileTimeVariable,
    /// `$!x`: an attribute read or stored through its variable name.
    Attribute,
    /// A declaration that got no slot and lives in the frame's environment.
    SlotlessDeclaration,
    /// A sigilless name (`my \x`, `constant x`) read under its term key.
    Term,
    /// A lexical type read from another scope than the one declaring it.
    LexicalType,
    /// `::T` of an enclosing routine or role.
    TypeCapture,
    /// A bare word: a type, a package, a constant or a call without arguments.
    BareWord,
    /// A value the compiler itself keeps under a made-up name.
    Temporary,
}

impl super::OpCode {
    /// Whether this reads or stores a variable that a scope of an enclosing
    /// frame declares, so that a closure's captures hold it. Asked here, so
    /// that no other module needs to spell a reason.
    // Cost: O(1).
    pub fn names_enclosing_lexical(&self) -> bool {
        matches!(
            self,
            Self::GetGlobal(_, ByNameReason::EnclosingLexical)
                | Self::SetGlobal(_, ByNameReason::EnclosingLexical)
        )
    }
}

impl super::OpCode {
    /// The constant of the name this instruction reads as that of a type, for
    /// one whose key a `$`-scalar of the name shares.
    // Cost: O(1).
    pub fn type_name_const(&self) -> Option<u32> {
        match self {
            Self::GetBareWord(idx, _)
            | Self::GetTypeCapture(idx)
            | Self::GetGlobal(idx, ByNameReason::LexicalType) => Some(*idx),
            _ => None,
        }
    }
}

impl super::OpCode {
    /// Whether this reads `$Pkg::x`, and not the term or type `Pkg::x`.
    // Cost: O(1).
    pub fn reads_package_variable(&self) -> bool {
        matches!(self, Self::GetGlobal(_, ByNameReason::PackageVariable))
    }
}
