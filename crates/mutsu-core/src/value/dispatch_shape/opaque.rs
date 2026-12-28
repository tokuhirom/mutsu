//! The opaque instance shapes (ADR-11276 slice 5): an instance of a built-in
//! class whose state lives in the interpreter's tables or in its attributes
//! (a lock, a socket, a scheduler, a compilation unit), and whose rows are its
//! class's own.
//!
//! Such a class used to have no shape: each of its call sites asked a
//! per-class `owners_of` hook for the owners to look its rows up under. A
//! shape makes the table answer it from every entry (the VM's native entry,
//! the by-name and the mutating ones) through the one guard step, and the
//! shape itself names the owners its rows are found under, nearest first.
//!
//! An opaque shape reaches those owners' rows and nothing else: no `Mu`,
//! `Any` or `Cool` row, and no role's. Whatever the class does not declare
//! itself (`gist`, `raku`, `Bool`, `WHICH`, the list methods) is answered as
//! it was before the shape existed, by the interpreter's default object
//! protocol. Its owners need no catalog MRO: they are listed here.

use super::DispatchShape;

/// The type a receiver of the opaque shape `shape` is, and the owners its
/// rows are found under, nearest first; `None` for every other shape.
// Cost: O(1).
pub(super) const fn opaque(
    shape: DispatchShape,
) -> Option<(&'static str, &'static [&'static str])> {
    use DispatchShape as S;
    Some(match shape {
        S::Lock => ("Lock", &["Lock"]),
        S::LockAsync => ("Lock::Async", &["Lock::Async"]),
        S::LockConditionVariable => ("Lock::ConditionVariable", &["Lock::ConditionVariable"]),
        S::Cancellation => ("Cancellation", &["Cancellation"]),
        S::Semaphore => ("Semaphore", &["Semaphore"]),
        S::Thread => ("Thread", &["Thread"]),
        S::Tap => ("Tap", &["Tap"]),
        S::ListenSocket => (
            "IO::Socket::Async::ListenSocket",
            &["IO::Socket::Async::ListenSocket", "Tap"],
        ),
        S::Proc => ("Proc", &["Proc"]),
        S::SocketInet => ("IO::Socket::INET", &["IO::Socket::INET"]),
        S::SocketAsync => ("IO::Socket::Async", &["IO::Socket::Async"]),
        S::CatHandle => ("IO::CatHandle", &["IO::CatHandle"]),
        S::ThreadPoolScheduler => ("ThreadPoolScheduler", &["ThreadPoolScheduler"]),
        S::CurrentThreadScheduler => ("CurrentThreadScheduler", &["CurrentThreadScheduler"]),
        S::EncodingBuiltin => ("Encoding::Builtin", &["Encoding::Builtin"]),
        S::EncodingEncoder => (
            "Encoding::Encoder::Builtin",
            &["Encoding::Encoder::Builtin"],
        ),
        S::EncodingDecoder => (
            "Encoding::Decoder::Builtin",
            &["Encoding::Decoder::Builtin"],
        ),
        S::WalkList => ("WalkList", &["WalkList"]),
        S::ObjAt => ("ObjAt", &["ObjAt"]),
        S::ValueObjAt => ("ValueObjAt", &["ObjAt"]),
        S::WrapHandle => ("Routine::WrapHandle", &["Routine::WrapHandle"]),
        S::HyperConfiguration => ("HyperConfiguration", &["HyperConfiguration"]),
        S::CallFrame => ("CallFrame", &["CallFrame"]),
        S::PodDeclarator => ("Pod::Block::Declarator", &["Pod::Block::Declarator"]),
        S::Archetypes => ("Metamodel::Archetypes", &["Metamodel::Archetypes"]),
        S::CompUnit => ("CompUnit", &["CompUnit"]),
        S::CompUnitHandle => ("CompUnit::Handle", &["CompUnit::Handle"]),
        S::RepoInstallation => (
            "CompUnit::Repository::Installation",
            &["CompUnit::Repository::Installation"],
        ),
        S::RepoFileSystem => (
            "CompUnit::Repository::FileSystem",
            &["CompUnit::Repository::FileSystem"],
        ),
        S::RepoDistribution => (
            "CompUnit::Repository::Distribution",
            &["CompUnit::Repository::Distribution"],
        ),
        S::LazyDistribution => (
            "CompUnit::Repository::Installation::LazyDistribution",
            &["CompUnit::Repository::Installation::LazyDistribution"],
        ),
        S::DistributionHash => ("Distribution::Hash", &["Distribution::Hash"]),
        S::DistributionPath => ("Distribution::Path", &["Distribution::Path"]),
        S::Supply => ("Supply", &["Supply"]),
        S::ProcAsync => ("Proc::Async", &["Proc::Async"]),
        S::Promise => ("Promise", &["Promise"]),
        S::PromiseVow => ("Promise::Vow", &["Promise::Vow"]),
        S::Channel => ("Channel", &["Channel"]),
        S::HyperSeq => ("HyperSeq", &["HyperSeq"]),
        S::RaceSeq => ("RaceSeq", &["RaceSeq"]),
        S::Distro => ("Distro", &["Distro"]),
        S::Kernel => ("Kernel", &["Kernel"]),
        S::Vm => ("VM", &["VM"]),
        S::RakuSystemic => ("Raku", &["Raku"]),
        S::Compiler => ("Compiler", &["Compiler"]),
        S::Iterator => ("Iterator", &["Iterator"]),
        S::PredictiveIterator => ("PredictiveIterator", &["PredictiveIterator", "Iterator"]),
        S::Stash => ("Stash", &["Stash"]),
        S::Signature => ("Signature", &["Signature"]),
        S::Parameter => ("Parameter", &["Parameter"]),
        // An enum member by its payload kind: the roles Rakudo composes into
        // every enum type, the more specific first (ADR-11276 §9.125).
        S::EnumNumeric => ("NumericEnumeration", &["NumericEnumeration", "Enumeration"]),
        S::EnumStringy => ("StringyEnumeration", &["StringyEnumeration", "Enumeration"]),
        S::EnumGeneric => ("Enumeration", &["Enumeration"]),
        // The node classes whose builders are rows: each builder's handler
        // declines a node of another class, and no name is declared twice.
        S::RakuAstNode => (
            "RakuAST::Node",
            &[
                "RakuAST::Node",
                "RakuAST::Expression",
                "RakuAST::PrimeThunk",
                "RakuAST::BlockThunk",
                "RakuAST::StatementList",
                "RakuAST::CompUnit",
                "RakuAST::Statement::Expression",
                "RakuAST::ArgList",
                "RakuAST::ApplyInfix",
                "RakuAST::Routine",
                "RakuAST::Parameter",
                "RakuAST::Doc::Paragraph",
                "RakuAST::Doc::Markup",
                "RakuAST::Doc::Block",
                "RakuAST::Doc::Declarator",
                "RakuAST::Name",
                "RakuAST::Block",
                "RakuAST::Statement::For",
                "RakuAST::Doc::DeclaratorTarget",
                "RakuAST::CheckTime",
                "RakuAST::Declaration",
                "RakuAST::PlaceholderParameterOwner",
                "RakuAST::ScopePhaser",
                "RakuAST::VarDeclaration::Simple",
                "RakuAST::Var::Lexical",
            ],
        ),
        S::RakuAstOrigin => ("RakuAST::Origin", &["RakuAST::Origin"]),
        S::RakuAstOriginSource => ("RakuAST::Origin::Source", &["RakuAST::Origin::Source"]),
        S::RakuAstOriginMatch => ("RakuAST::Origin::Match", &["RakuAST::Origin::Match"]),
        S::RakuAstDeclarationExternalSetting => (
            "RakuAST::Declaration::External::Setting",
            &[
                "RakuAST::Declaration::External::Setting",
                "RakuAST::Declaration::External",
            ],
        ),
        S::RakuAstDeclarationExternalConstant => (
            "RakuAST::Declaration::External::Constant",
            &[
                "RakuAST::Declaration::External::Constant",
                "RakuAST::Declaration::External",
            ],
        ),
        // Rakudo 2026.11's MRO: `Import` inherits `compile-time-value` from
        // `External::Constant` and `lexical-name` from `External` (#19059).
        S::RakuAstDeclarationImport => (
            "RakuAST::Declaration::Import",
            &[
                "RakuAST::Declaration::Import",
                "RakuAST::Declaration::External::Constant",
                "RakuAST::Declaration::External",
            ],
        ),
        S::RakuAstDeclarationLexicalPackage => (
            "RakuAST::Declaration::LexicalPackage",
            &["RakuAST::Declaration::LexicalPackage"],
        ),
        S::RakuAstImplicitDeclaration => (
            "RakuAST::VarDeclaration::Implicit::Special",
            &[
                "RakuAST::VarDeclaration::Implicit::Special",
                "RakuAST::VarDeclaration::Implicit",
            ],
        ),
        _ => return None,
    })
}

/// The built-in classes whose instances have an opaque shape, beyond the one
/// each shape is named after: `Lock::Soft` is answered by `Lock`'s methods.
pub(super) const ALIASES: [(&str, DispatchShape); 13] = [
    // An archetypes instance reports rakudo's NQP class name.
    ("Metamodel::Archetypes", DispatchShape::Archetypes),
    ("Lock::Soft", DispatchShape::Lock),
    // `Seq.from-loop(&body)`'s iterator: an `Iterator` whose state is its body.
    ("FromLoopIterator", DispatchShape::Iterator),
    // `Seq.new($iterator).head($n)`'s iterator (rakudo's `NextNValues`): an
    // `Iterator` over the wrapped one that stops after `$n` pulls.
    ("HeadIterator", DispatchShape::Iterator),
    // A lazy `Str.comb(Regex)`'s iterator: an `Iterator` resuming a regex
    // scan (#9929).
    ("RegexCombIterator", DispatchShape::Iterator),
    ("Perl", DispatchShape::RakuSystemic),
    // The declarations a scope makes by itself; the rows tell them apart.
    (
        "RakuAST::VarDeclaration::Implicit::BlockTopic",
        DispatchShape::RakuAstImplicitDeclaration,
    ),
    (
        "RakuAST::VarDeclaration::Implicit::Outer",
        DispatchShape::RakuAstImplicitDeclaration,
    ),
    (
        "RakuAST::VarDeclaration::Implicit::Routine",
        DispatchShape::RakuAstImplicitDeclaration,
    ),
    (
        "RakuAST::VarDeclaration::Implicit::EnumValue",
        DispatchShape::RakuAstImplicitDeclaration,
    ),
    // A name of the scope around the code; it has no compile-time value.
    (
        "RakuAST::Declaration::External",
        DispatchShape::RakuAstImplicitDeclaration,
    ),
    // `$*ARGFILES` / `IO::ArgFiles.new(@files)`: a cat handle over the
    // program's arguments, answered by `IO::CatHandle`'s rows (#17754).
    ("IO::ArgFiles", DispatchShape::CatHandle),
    // `Proc::Async.stdout` / `.stderr`: a `Supply` subclass (#16667).
    (
        crate::value::supply_class::PROC_ASYNC_PIPE,
        DispatchShape::Supply,
    ),
];
