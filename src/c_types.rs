//! The C types a NativeCall signature or struct field can name, and the Raku
//! type names that map to them. A pure table, below the parser, so the
//! parser can ask whether a bare name is a native type without naming the
//! runtime (#10779). The marshalling itself is `runtime::nativecall`.

/// A C type a native parameter or return value can take.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CType {
    Void,
    I8,
    I16,
    I32,
    I64,
    U8,
    U16,
    U32,
    U64,
    F32,
    F64,
    /// `Str` marshalled as a NUL-terminated `char*` (input only in the MVP).
    Str,
    /// Opaque `Pointer` / `Pointer[T]` — carried as an integer address.
    Pointer,
    /// `CArray[T]` — a contiguous C buffer whose element C type is carried in
    /// the `ParamSpec::elem` (`runtime::nativecall`) field (a scalar numeric type, or `Str` for a
    /// `char**`). Passed as a pointer to the first element.
    CArray,
    /// `Blob` / `Buf` / `buf8` — a byte buffer passed as a pointer to **its own**
    /// bytes (`char*` / `void*`). Unlike `Str`, it is not NUL-terminated and may
    /// carry embedded NULs, and the callee may write into it (an out-buffer,
    /// e.g. `SSL_read` / `BIO_read`) — which needs no copy back, because the
    /// memory C wrote into is the Raku object's storage (ADR-0015 P2).
    Buf,
    /// A `&callback (Sig)` parameter: the Raku `Callable` argument is marshalled
    /// to a real C function pointer that re-enters the VM (ADR-0063). The
    /// callback's own C signature lives in `ParamSpec::callback`.
    Callback,
}

impl CType {
    /// Map a Raku type-constraint name (from a signature) to a C type.
    /// Returns `None` for an unrecognized / unsupported type name.
    // Cost: O(1), a match over constant strings.
    pub fn from_type_name(name: &str) -> Option<CType> {
        Some(match name {
            // `bool` is C's `_Bool`: one signed byte, same ABI slot as `int8`.
            "int8" | "bool" => CType::I8,
            "int16" => CType::I16,
            "int32" => CType::I32,
            "int64" | "long" | "longlong" | "ssize_t" | "int" | "Int" => CType::I64,
            "uint8" | "byte" => CType::U8,
            "uint16" => CType::U16,
            "uint32" => CType::U32,
            "uint64" | "ulong" | "ulonglong" | "uint" | "size_t" => CType::U64,
            "num32" => CType::F32,
            "num64" | "num" | "Num" => CType::F64,
            // `str` is the native string type — still a NUL-terminated `char*`
            // at the C boundary (DBDish::Pg declares `PQconnectdb(str ...)`).
            "Str" | "str" => CType::Str,
            "Pointer" | "OpaquePointer" => CType::Pointer,
            // A byte buffer passed as a `void*` to its raw bytes. `blob8`/`buf8`
            // are the `uint8` parametric spellings; the bracketed forms
            // (`Buf[uint8]`) are handled by the caller stripping to the stem.
            "Blob" | "Buf" | "buf8" | "blob8" => CType::Buf,
            _ => return None,
        })
    }
}
