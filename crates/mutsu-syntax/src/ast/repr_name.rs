//! The representations a type may be declared with (`is repr("CStruct")`).

/// The representations rakudo's VM registers, by the name `is repr` takes.
const KNOWN_REPRS: &[&str] = &[
    "P6opaque",
    "P6int",
    "P6num",
    "P6str",
    "P6bigint",
    "CStruct",
    "CUnion",
    "CPPStruct",
    "CPointer",
    "CArray",
    "CStr",
    "NativeCall",
    "VMArray",
    "VMHash",
    "VMIter",
    "VMException",
    "Uninstantiable",
    "HashAttrStore",
    "NativeRef",
    "SCRef",
    "NFA",
    "ReentrantMutex",
    "ConditionVariable",
    "Semaphore",
    "ConcBlockingQueue",
    "Decoder",
    "AsyncTask",
    "MVMContext",
    "MVMCapture",
    "MVMContinuation",
    "MVMCode",
    "MVMOSHandle",
    "MVMString",
    "KnowHOWREPR",
];

/// The registered representation named `name`.
// Cost: O(1), over a fixed table of names.
pub fn known_repr(name: &str) -> Option<&'static str> {
    KNOWN_REPRS.iter().copied().find(|known| *known == name)
}
