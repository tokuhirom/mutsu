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

    // Gaps.
    /// A lexical of an enclosing scope, or a name declared nowhere: the two
    /// are not told apart yet.
    FreeVariable,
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
