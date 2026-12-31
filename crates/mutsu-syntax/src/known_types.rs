//! Whether a name is a built-in type constraint. A pure table, below the parser,
//! so the RakuAST frontend can ask it without naming the runtime (ADR-15760 slice P).

/// Every built-in type name `is_known_type_constraint` accepts, besides the
/// native integer types (`crate::native_types::NATIVE_INT_TYPES`).
const KNOWN_TYPE_NAMES: &[&str] = &[
    "Int",
    "UInt",
    "Num",
    "Str",
    "Bool",
    "Array",
    "Hash",
    "Rat",
    "FatRat",
    "Complex",
    "Real",
    "Numeric",
    "Rational",
    "atomicint",
    "int",
    "num",
    "num32",
    "num64",
    "str",
    // Core types
    "Mu",
    "Any",
    "Cool",
    "Enumeration",
    "NumericEnumeration",
    "StringyEnumeration",
    "NumericStringyEnumeration",
    "Nil",
    "Pair",
    "Map",
    "List",
    "Slip",
    "Seq",
    "Range",
    "Set",
    "SetHash",
    "Bag",
    "BagHash",
    "Mix",
    "MixHash",
    "QuantHash",
    "Blob",
    "Buf",
    // Native sized buffer aliases: blob8 == Blob[uint8], buf16 == Buf[uint16], etc.
    // (utf8/utf16/utf32 are already listed below.)
    "blob",
    "buf",
    "blob8",
    "blob16",
    "blob32",
    "blob64",
    "buf8",
    "buf16",
    "buf32",
    "buf64",
    "Junction",
    "Match",
    "Cursor",
    "Regex",
    "Block",
    "Callable",
    "Code",
    "Sub",
    "Method",
    "Submethod",
    "Routine",
    "Capture",
    "Signature",
    "Parameter",
    "Whatever",
    "WhateverCode",
    "HyperWhatever",
    "Format",
    "Version",
    "Date",
    "DateTime",
    "Instant",
    "Duration",
    "Failure",
    "Exception",
    "Backtrace",
    "Scalar",
    "Proxy",
    "Label",
    "Grammar",
    // Allomorphs
    "Allomorph",
    "IntStr",
    "NumStr",
    "RatStr",
    "ComplexStr",
    // Meta types
    "Attribute",
    "Compiler",
    "Distro",
    "Kernel",
    "Macro",
    "ObjAt",
    "ValueObjAt",
    "Stash",
    "PseudoStash",
    "Raku",
    "Perl",
    "VM",
    "Variable",
    // The bootstrap type of an unbound `my ::T $x` capture variable.
    "NQPMu",
    "NQPMatchRole",
    // Array-like
    "array",
    "Hashray",
    // Numeric subtypes
    "byte",
    "uint",
    // IO types
    "IO",
    // Ref types
    "IntAttrRef",
    "IntLexRef",
    "IntPosRef",
    "NumAttrRef",
    "NumLexRef",
    "NumPosRef",
    "StrAttrRef",
    "StrLexRef",
    "StrPosRef",
    "UIntAttrRef",
    "UIntLexRef",
    "UIntPosRef",
    "ScalarVAR",
    // String types
    "StrDistance",
    // Iteration
    "IterationBuffer",
    // Deprecation
    "Deprecation",
    "Distribution",
    // Operators
    "Operator",
    "OperatorProperties",
    // Unicode types
    "Unicode",
    "Uni",
    "NFC",
    "NFD",
    "NFKC",
    "NFKD",
    "utf8",
    "utf16",
    "utf32",
    "SignedBlob",
    "UnsignedBlob",
    // Concurrent types
    "Cancellation",
    "Channel",
    "CurrentThreadScheduler",
    "Promise",
    "PromiseStatus",
    "Semaphore",
    "Supplier",
    "Supply",
    "Tap",
    "Thread",
    "ThreadPoolScheduler",
    "Scheduler",
    // Hyper/Parallel
    "HyperConfiguration",
    "HyperSeq",
    "ParallelSequence",
    "RaceSeq",
    // Slang
    "Slang",
    // Lock
    "Lock",
    // CallFrame
    "CallFrame",
    // CompUnit
    "CompUnit",
    // Core roles
    "Associative",
    "Positional",
    "PositionalBindFailover",
    "Iterable",
    "Iterator",
    "PredictiveIterator",
    "Sequence",
    "Stringy",
    "Baggy",
    "Mixy",
    "Setty",
    "Dateish",
    "Systemic",
    "Encoding",
    "Formatter",
    "ForeignCode",
    "Collation",
    // Process/system
    "Proc",
    "Signal",
    "Order",
    "Endian",
    // RakuAST (top-level namespace only; RakuAST::* compound names are
    // not covered here — see is_known_compound_type)
    "RakuAST",
];

const KNOWN_SECTIONS: &[&[&str]] = &[crate::native_types::NATIVE_INT_TYPES, KNOWN_TYPE_NAMES];

/// [`KNOWN_SECTIONS`] as a hashed set: a user type name, which is in neither
/// list, was ~25 string comparisons through the `matches!` this replaced.
static KNOWN_TYPES: crate::static_str_set::StaticStrSet<
    { crate::static_str_set::slots_for(KNOWN_SECTIONS) },
> = crate::static_str_set::StaticStrSet::new(KNOWN_SECTIONS);

// Cost: O(k), k = length of `constraint` (one hashed probe of a fixed set).
pub fn is_known_type_constraint(constraint: &str) -> bool {
    if KNOWN_TYPES.contains(constraint) {
        return true;
    }
    // Handle parameterized types like Array[Int], Hash[Str], etc. `ends_with`
    // is O(1) and rejects every unparameterized name, so it gates the `[` scan
    // rather than following it (#7696).
    constraint.ends_with(']')
        && crate::str_scan::split_once_bracket(constraint)
            .is_some_and(|(base, _)| is_known_type_constraint(base))
}

/// Well-known nullary value terms that resolve as a bareword — e.g.
/// `IterationEnd`, the `Mu`-typed iterator sentinel. Unlike a type object or an
/// enum value, these are neither types nor enums, so they need a separate list.
/// A parser that must decide whether a bareword is a *complete* nullary term or
/// the head of a listop call (e.g. the `?? then !!` ternary guard) treats these
/// as complete terms.
// Cost: O(1).
pub fn is_builtin_constant_term(name: &str) -> bool {
    matches!(name, "IterationEnd")
}

/// The canonical parameterized name of a sized Buf/Blob alias (`buf8` ->
/// `Buf[uint8]`), or `None` for any other name.
// Cost: O(1) (a match over ten short literals).
pub fn buf_type_alias(name: &str) -> Option<&'static str> {
    Some(match name {
        "blob8" => "Blob[uint8]",
        "blob16" => "Blob[uint16]",
        "blob32" => "Blob[uint32]",
        "blob64" => "Blob[uint64]",
        "buf8" => "Buf[uint8]",
        "buf16" => "Buf[uint16]",
        "buf32" => "Buf[uint32]",
        "buf64" => "Buf[uint64]",
        "utf8" => "Blob[uint8]",
        "utf16" => "Blob[uint16]",
        "utf32" => "Blob[uint32]",
        _ => return None,
    })
}

/// Normalize Buf/Blob type aliases to canonical form.
// Cost: O(n), n = the name's length (the copy).
pub fn normalize_buf_type_name(name: &str) -> String {
    buf_type_alias(name).unwrap_or(name).to_string()
}

/// The built-in types that take no type argument: `Int[0]` and `Seq[Int]`
/// are X::NotParametric in rakudo.
// Cost: O(1).
pub fn is_non_parametric_builtin_type_name(name: &str) -> bool {
    matches!(
        name,
        "Any"
            | "Mu"
            | "Cool"
            | "Int"
            | "int"
            | "num"
            | "str"
            | "UInt"
            | "Num"
            | "Rat"
            | "FatRat"
            | "Complex"
            | "Str"
            | "Bool"
            | "IntStr"
            | "NumStr"
            | "RatStr"
            | "ComplexStr"
            | "Allomorph"
            | "Pair"
            | "Map"
            | "List"
            | "Slip"
            | "Seq"
            | "HyperSeq"
            | "RaceSeq"
            | "Range"
            | "Capture"
            | "Junction"
            | "Order"
            | "Unicode"
            | "Version"
            | "Regex"
            | "Match"
            | "Grammar"
            | "Code"
            | "Block"
            | "WhateverCode"
            | "Routine"
            | "Sub"
            | "Method"
            | "Submethod"
            | "Macro"
            | "Signature"
            | "Parameter"
            | "Attribute"
            | "Variable"
            | "Scalar"
            | "Proxy"
            | "Whatever"
            | "HyperWhatever"
            | "ObjAt"
            | "ValueObjAt"
            | "Label"
            | "Failure"
            | "Exception"
            | "Backtrace"
            | "Date"
            | "DateTime"
            | "Instant"
            | "Duration"
            | "Promise"
            | "Supply"
            | "Supplier"
            | "Channel"
            | "Tap"
            | "Cancellation"
            | "Thread"
            | "Lock"
            | "Lock::Async"
            | "Semaphore"
            | "ThreadPoolScheduler"
            | "Proc"
            | "Proc::Async"
            | "IO::Path"
            | "IO::Handle"
            | "IO::CatHandle"
            | "IO::Special"
            | "IO::Socket::INET"
            | "IO::Notification"
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_listed_name_is_known() {
        for name in KNOWN_TYPE_NAMES
            .iter()
            .chain(crate::native_types::NATIVE_INT_TYPES)
        {
            assert!(is_known_type_constraint(name), "{name}");
            assert!(
                is_known_type_constraint(&format!("{name}[Int]")),
                "{name}[Int]"
            );
        }
        for name in [
            "",
            "Tag",
            "int128",
            "Str:D",
            "Strx",
            "[Int]",
            "Tag[Int]",
            "RakuAST::Node",
        ] {
            assert!(!is_known_type_constraint(name), "{name}");
        }
        assert!(crate::native_types::is_native_int_type("uint8"));
        assert!(!crate::native_types::is_native_int_type("Int"));
    }
}
