//! Name tables and pure helpers that both the compiler and the runtime read.
//! They name nothing above the bytecode, so they live here, where both can
//! reach them (ADR-22524 D3).

use crate::ast::ParamDef;
use crate::value::{Value, ValueView};

/// The lowercase names mutsu applies as positional run-time state. Any other lowercase name is an ordinary
/// module that happens to be spelled like a pragma (`use vars <$x @y>`, whose
/// `sub EXPORT` a later BEGIN observes), so it is a BEGIN-time load.
// Cost: O(1), a fixed set of names compared against one string.
pub fn is_known_pragma_name(module: &str) -> bool {
    matches!(
        module,
        "strict"
            | "fatal"
            | "soft"
            | "nqp"
            | "isms"
            | "oo"
            | "class"
            | "experimental"
            | "customtrait"
            | "warnings"
            | "worries"
            | "precompilation"
            | "trace"
            | "internals"
            | "variables"
            | "attributes"
            | "dynamic-scope"
            | "newline"
    )
}

/// The built-in roles mutsu models natively rather than as a registered
/// `RoleDef`. They are still roles: in Rakudo each carries a
/// `ParametricRoleGroupHOW`, is composable with `but`/`does`, and shows up in
/// a mixed value's `+{...}` name suffix. This is the single list every
/// "is this name a role?" site consults; before it existed the
/// `but`-composition path and the `but`-on-a-type-object error path each kept
/// their own copy and disagreed, which is why `%h but Associative[Int,Int]`
/// died as "non-composable".
///
/// Some of these names ALSO have a real `RoleDef` in the registry (`Iterable`,
/// `Iterator`, `Dateish`, ... are pre-registered by the prelude). Listing them
/// here anyway is deliberate: every consumer ORs the two sources, so the list
/// can be read as "the complete set of core role names" without a caller having
/// to know which half of the model any given one lives in. `.HOW` reporting
/// (`methods_introspect`) and the class-header `does` validation both consult it
/// for exactly that reason — before they did, `Blob.HOW` said `ClassHOW` and
/// `class C does PositionalBindFailover {}` died as `X::InvalidType`.
pub const BUILTIN_ROLE_NAMES: &[&str] = &[
    "Positional",
    "Associative",
    "Callable",
    "Iterable",
    "Iterator",
    "PredictiveIterator",
    "Numeric",
    "Real",
    "Rational",
    "Stringy",
    "Mixy",
    "Setty",
    "Baggy",
    "QuantHash",
    "Blob",
    "Buf",
    "Dateish",
    "Scheduler",
    "Sequence",
    "PositionalBindFailover",
    "Systemic",
    "Awaitable",
    // Supplied as a real role with state by `ENUMERATION_ROLE_PRELUDE`, so
    // most consumers see it through `has_role`. It is listed here too because
    // one consumer runs BEFORE any prelude is registered: the compiler
    // qualifies a class header's `does` parent with the enclosing package
    // unless the name is a known core type, so without this entry
    // `unit module M; class C does Enumeration` compiled a parent named
    // `M::Enumeration` that nothing could ever resolve.
    "Enumeration",
    "NumericEnumeration",
    "StringyEnumeration",
];

/// Is `name` one of [`BUILTIN_ROLE_NAMES`]?
pub fn is_builtin_role_name(name: &str) -> bool {
    BUILTIN_ROLE_NAMES.contains(&name)
}

/// Built-in types a user class may name as an `is`/`does` parent.
pub const BUILTIN_PARENT_TYPES: &[&str] = &[
    "Mu",
    "Any",
    "Cool",
    "Int",
    "Num",
    "Str",
    "Bool",
    "Rat",
    "FatRat",
    "Complex",
    "Array",
    "Hash",
    "List",
    "Map",
    "Set",
    "Bag",
    "Mix",
    "SetHash",
    "BagHash",
    "MixHash",
    "Range",
    "Pair",
    "IO",
    "IO::Path",
    "IO::Path::Unix",
    "IO::Path::Win32",
    "IO::Path::Cygwin",
    "IO::Path::QNX",
    "IO::Handle",
    "IO::Spec",
    "IO::Spec::Unix",
    "IO::Spec::Win32",
    "IO::Spec::Cygwin",
    "IO::Spec::QNX",
    "Regex",
    "Match",
    "Junction",
    "Exception",
    "Failure",
    "Version",
    "Nil",
    "Block",
    "Code",
    "Routine",
    "Sub",
    "Method",
    "Seq",
    "Slip",
    "Whatever",
    "WhateverCode",
    "HyperWhatever",
    "Callable",
    "Numeric",
    "Real",
    "Stringy",
    "Positional",
    "Associative",
    "Order",
    "Endian",
    "Proc",
    "Proc::Async",
    "Supply",
    "Supplier",
    // Scheduler is a composable built-in role in Raku (ParametricRoleGroupHOW);
    // a class may `does Scheduler` and supply its own `cue` (e.g. the
    // Test::Scheduler dist: `class Test::Scheduler does Scheduler {...}`).
    "Scheduler",
    "Setty",
    "Baggy",
    "Mixy",
    "Date",
    "DateTime",
    // Dateish is a real composable role in Raku (both Date and DateTime
    // themselves `does Dateish`); a user class may `does Dateish` and supply
    // its own state/private `!formatter`, e.g. TOML::Thumb's `Time::Local`.
    "Dateish",
    "Capture",
    "Grammar",
    "Parameter",
    "Proxy",
    "Signature",
    "Stash",
    "PseudoStash",
    "Metamodel::ClassHOW",
    "Perl6::Metamodel::ClassHOW",
    "Metamodel::GrammarHOW",
    "Perl6::Metamodel::GrammarHOW",
    "Metamodel::ParametricRoleHOW",
    "Perl6::Metamodel::ParametricRoleHOW",
];

/// NQP unboxes a numeric literal at its call site before a string op sees it.
/// A runtime numeric object still fails native string unboxing.
// Cost: O(n), n = digits in the literal's string form.
pub fn nqp_string_literal(val: &Value) -> Option<Value> {
    matches!(
        val.view(),
        ValueView::Int(_) | ValueView::Num(_) | ValueView::Rat(..)
    )
    .then(|| Value::str(val.to_string_value()))
}

/// Compute the function-form parameter lists for an `our method` / `my
/// method` registered as a package-scoped / lexically-scoped function: with
/// an explicit invocant (`$self:` or `Int:D:`) the signature is kept;
/// otherwise a `self` parameter is prepended so the first argument gets
/// bound as `self` when calling this as a function.
pub fn method_sub_form_params(
    effective_params: &[String],
    effective_param_defs: &[ParamDef],
) -> (Vec<String>, Vec<ParamDef>) {
    let has_explicit_invocant = effective_param_defs.iter().any(|p| p.is_invocant);
    if has_explicit_invocant {
        (effective_params.to_vec(), effective_param_defs.to_vec())
    } else {
        // Prepend "self" as first param so the first argument
        // gets bound as `self` when calling this as a function.
        let mut sub_params = vec!["self".to_string()];
        sub_params.extend(
            effective_params
                .iter()
                .filter(|p| p.as_str() != "self")
                .cloned(),
        );
        let self_param = crate::ast::ParamDef {
            spans: Default::default(),
            trait_host: Default::default(),
            implicit_invocant: true,
            does_target: Default::default(),
            target: Default::default(),
            type_capture: None,
            type_capture_smiley: None,
            name: "self".to_string(),
            default: None,
            multi_invocant: true,
            required: false,
            named: false,
            named_alias: false,
            slurpy: false,
            double_slurpy: false,
            onearg: false,
            sigilless: false,
            type_constraint: None,
            literal_value: None,
            sub_signature: None,
            where_constraint: None,
            traits: Vec::new(),
            optional_marker: false,
            outer_sub_signature: None,
            code_signature: None,
            is_invocant: false,
            shape_constraints: None,
            block_param: false,
            code: Default::default(),
            trait_args: Vec::new(),
        };
        let mut sub_param_defs = vec![self_param];
        sub_param_defs.extend(
            effective_param_defs
                .iter()
                .filter(|p| !p.is_invocant)
                .cloned(),
        );
        (sub_params, sub_param_defs)
    }
}

/// Check if a name is a known pseudo-package (MY, OUTER, CORE, etc.)
pub fn is_pseudo_package_name(name: &str) -> bool {
    matches!(
        name,
        "SETTING"
            | "CALLER"
            | "CALLERS"
            | "OUTER"
            | "OUTERS"
            | "CORE"
            | "GLOBAL"
            | "MY"
            | "OUR"
            | "DYNAMIC"
            | "UNIT"
            | "LEXICAL"
            | "CLIENT"
    )
}

pub fn is_builtin_type(name: &str) -> bool {
    matches!(
        name,
        "Hash"
            | "Array"
            | "Int"
            | "Num"
            | "Rat"
            | "FatRat"
            | "Complex"
            | "Str"
            | "Bool"
            | "Pair"
            | "Map"
            | "QuantHash"
            | "Set"
            | "Bag"
            | "Mix"
            | "List"
            | "Seq"
            | "HyperSeq"
            | "RaceSeq"
            | "Range"
            | "Any"
            | "Mu"
            | "Cool"
            | "Real"
            | "Numeric"
            | "Rational"
            | "Stringy"
            | "Positional"
            | "Associative"
            | "Enumeration"
            | "Failure"
            | "Exception"
            | "Order"
            | "Unicode"
            | "Uni"
            | "NFC"
            | "NFD"
            | "NFKC"
            | "NFKD"
            | "Version"
            | "Nil"
            | "Regex"
            | "Block"
            | "Routine"
            | "Sub"
            | "Callable"
            | "Method"
            | "IO"
            | "Proc"
            | "Slip"
            | "Duration"
            | "Date"
            | "DateTime"
            | "Dateish"
            | "ObjAt"
            | "ValueObjAt"
            | "Code"
            | "Capture"
            | "Junction"
            | "Match"
            | "NQPMatchRole"
            | "Signature"
            | "Parameter"
            | "WhateverCode"
            | "HyperWhatever"
            | "Stash"
            | "PseudoStash"
            | "StrDistance"
            | "Scalar"
            | "SetHash"
            | "BagHash"
            | "MixHash"
            | "Setty"
            | "Baggy"
            | "Mixy"
            | "Grammar"
            | "Submethod"
            | "Label"
            | "Lock"
            | "Semaphore"
            | "Whatever"
            | "Format"
            | "Formatter"
            | "Formatter::Syntax"
            | "Instant"
            | "Buf"
            | "Blob"
            | "blob8"
            | "buf8"
            | "blob16"
            | "buf16"
            | "blob32"
            | "buf32"
            | "blob64"
            | "buf64"
            | "Endian"
            | "Kernel"
            | "CX::Warn"
            | "CX::Return"
            | "X::AdHoc"
            | "CompUnit"
            | "CompUnit::Handle"
            | "CompUnit::DependencySpecification"
            | "CompUnit::Repository"
            | "CompUnit::Repository::FileSystem"
            | "CompUnit::Repository::Installation"
            | "CompUnit::RepositoryRegistry"
            | "Distribution"
            | "Distribution::Hash"
            | "CompUnit::Repository::Distribution"
            | "CompUnit::Repository::Installation::LazyDistribution"
            | "Distribution::Path"
            | "Proxy"
            | "CallFrame"
            | "Backtrace"
            | "array"
            | "UInt"
            | "NativeInt"
            | "int8"
            | "int16"
            | "int32"
            | "int64"
            | "uint8"
            | "uint16"
            | "uint32"
            | "uint64"
            | "byte"
            | "int"
            | "uint"
            | "atomicint"
            // The C-width aliases from `NativeCall::Types` (see
            // `runtime::native_types::NATIVE_INT_TYPES`): naming one as a
            // term has to yield the type object, or `nativesizeof(ulong)`
            // sees a bare string.
            | "long"
            | "ulong"
            | "longlong"
            | "ulonglong"
            | "size_t"
            | "ssize_t"
            | "bool"
            | "num"
            | "num32"
            | "num64"
            | "str"
            | "IntStr"
            | "NumStr"
            | "RatStr"
            | "ComplexStr"
            | "Allomorph"
            | "Attribute"
            | "Collation"
            | "Cursor"
            | "Deprecation"
            | "X"
            | "Channel"
            | "Supply"
            | "Supplier"
            | "Promise"
            // The `PROCESS` pseudo-package names its own stash.
            | "PROCESS"
    )
    // Every row of the builtin type catalog is a core type too, so a type
    // added there resolves to its type object without a second list here
    // (`Macro` used to fall through to the name as a `Str`).
        || crate::builtin_types::catalog::builtin_type_info(name).is_some()
    // Every core ROLE is a core type name too. Consulting the single
    // core-role oracle instead of re-listing them here is what makes
    // `Sequence` / `PositionalBindFailover` (which have no registry entry of
    // any kind) resolve to their type objects as barewords.
        || is_builtin_role_name(name)
        || {
            // Handle parameterized types like Buf[uint8], Array[Int], etc.
            if let Some(open) = name.find('[')
                && name.ends_with(']')
                && open > 0
            {
                is_builtin_type(&name[..open])
            } else {
                false
            }
        }
}
