//! Minimal NativeCall (C FFI) support.
//!
//! A sub declared with the `is native(...)` trait and a `{ * }` body is not run
//! as Raku code; instead, at call time we `dlopen` the named shared library,
//! `dlsym` the symbol, build a libffi CIF from the declared parameter / return
//! types, marshal the Raku argument `Value`s into C values, perform the call,
//! and marshal the C return value back into a `Value`.
//!
//! Supported so far: scalar C types (signed/unsigned 8/16/32/64-bit integers,
//! 32/64-bit floats), `Str` passed as a NUL-terminated `char*`, an opaque
//! `Pointer`, `CArray[T]` (a contiguous C buffer / `char**` for `CArray[Str]`,
//! whose C-side data is copied back into the Raku array after the call so an
//! out-array fill is visible), `Blob`/`Buf` passed as a pointer to the object's
//! **own** storage (so an out-buffer fill needs no copy back at all — see
//! [docs/nativecall-repr-bodies.md](../../docs/nativecall-repr-bodies.md)), and
//! `is repr('CStruct')` types as **opaque native handles passed by pointer**
//! (returned wrapped in an instance of the declared class, e.g. OpenSSL's
//! `SSL` / `SSL_CTX` / `SSL_METHOD`), and a `&callback (Sig)` parameter, whose
//! Raku `Callable` argument is marshalled to a real C function pointer that
//! re-enters the VM (`nativecall_callback.rs`, ADR-0063). The library name may
//! be supplied by a code object (`is native(&ssl-lib)`), resolved at bind time.
//! By-value CStructs (field layout marshalling) remain follow-up work.

use crate::value::{RuntimeError, Value, ValueView};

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
    /// the [`ParamSpec::elem`] field (a scalar numeric type, or `Str` for a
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
    /// callback's own C signature lives in [`ParamSpec::callback`].
    Callback,
}

impl CType {
    /// Map a Raku type-constraint name (from a signature) to a C type.
    /// Returns `None` for an unrecognized / unsupported type name.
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

/// One native parameter: its C type plus whether it was declared `is rw`.
/// An `is rw` `Pointer` is an *out-parameter*: C receives a `void**` and writes
/// the resulting pointer back into the caller's `Pointer` object.
// Fields are read only in the `libffi` build (the wasm stub ignores them).
#[cfg_attr(not(feature = "libffi"), allow(dead_code))]
#[derive(Debug, Clone)]
pub struct ParamSpec {
    pub ct: CType,
    pub is_rw: bool,
    /// Element C type when `ct == CType::CArray` (`None` otherwise).
    pub elem: Option<CType>,
    /// The callback's own C signature when `ct == CType::Callback` (`None`
    /// otherwise) — boxed so an ordinary scalar parameter stays word-sized.
    pub callback: Option<Box<CallbackSig>>,
}

impl ParamSpec {
    /// A plain (non-`CArray`, non-callback) parameter of the given C type.
    pub fn scalar(ct: CType, is_rw: bool) -> ParamSpec {
        ParamSpec {
            ct,
            is_rw,
            elem: None,
            callback: None,
        }
    }

    /// A `CArray[T]` parameter; `elem` is `None` for the unparameterized
    /// `CArray` spelling, whose element type is read off the argument.
    pub fn carray(elem: Option<CType>, is_rw: bool) -> ParamSpec {
        ParamSpec {
            ct: CType::CArray,
            is_rw,
            elem,
            callback: None,
        }
    }
}

/// A type object a callback parameter was declared as. Equality and the
/// `Debug` text (which keys the closure intern table) go by the type itself.
#[cfg_attr(not(feature = "libffi"), allow(dead_code))]
#[derive(Clone)]
pub struct DeclaredType(pub Value);

impl std::fmt::Debug for DeclaredType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "DeclaredType({})", self.0.to_string_value())
    }
}

impl PartialEq for DeclaredType {
    fn eq(&self, other: &Self) -> bool {
        self.0 == other.0
    }
}

impl Eq for DeclaredType {}

/// The C signature of a `&callback (Sig)` parameter: what the C side will pass
/// to, and expect back from, the function pointer mutsu hands it.
#[cfg_attr(not(feature = "libffi"), allow(dead_code))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallbackSig {
    pub params: Vec<CType>,
    /// Per parameter, the declared type object when it is a user class
    /// (`class archive is repr('CPointer')`) or a parameterized `CArray[T]`:
    /// the callback receives an instance of it, as in rakudo, rather than a
    /// bare `Pointer`.
    pub param_types: Vec<Option<DeclaredType>>,
    pub ret: CType,
}

/// The resolved descriptor for one `is native` sub: which library/symbol to
/// call and the C signature to marshal against.
// In a non-`libffi` build (wasm) the fields are only written, never read (the
// `call_native` stub just errors), so suppress the dead-code lint there.
#[cfg_attr(not(feature = "libffi"), allow(dead_code))]
#[derive(Debug, Clone)]
pub struct NativeCallSpec {
    /// Library path/name as written in `is native(...)`. `None` means the trait
    /// had no argument (look the symbol up in the C library / main program).
    pub library: Option<String>,
    /// C symbol name — from `is symbol('...')` if present, else the sub name.
    pub symbol: String,
    pub params: Vec<ParamSpec>,
    pub ret: CType,
    /// When the return type is a user-declared `is repr('CStruct')` class (an
    /// opaque native handle passed by pointer, e.g. OpenSSL's `SSL` / `SSL_CTX`
    /// / `SSL_METHOD`), `ret` is [`CType::Pointer`] and this holds the class
    /// name so the returned address is wrapped in an instance of that class
    /// (rather than a bare `Pointer`). `None` for a plain `Pointer` return.
    pub ret_struct: Option<String>,
    /// A already-resolved function entry point, bypassing `library`/`symbol`
    /// lookup. Set by `nativecast(<Signature>, $ptr)`, which turns a raw C
    /// function pointer obtained at runtime (`dlsym`) into something callable —
    /// there is no symbol name to look up, only the address.
    pub entry: Option<usize>,
}

/// Candidate OS library file names for a `is native(<arg>)` argument, applying
/// Raku's convention of supplying the platform prefix/suffix when only a bare
/// stem is given. Several candidates are returned because the unversioned dev
/// symlink (`libfoo.so`) is often a linker script or absent on a runtime-only
/// system, while the versioned runtime object (`libfoo.so.N`) is present.
#[cfg(feature = "libffi")]
pub(crate) fn resolve_library_candidates(library: &Option<String>) -> Vec<String> {
    let c_runtime: &[&str] = if cfg!(target_os = "macos") {
        &["libSystem.dylib", "libSystem.B.dylib"]
    } else {
        &["libc.so.6"]
    };
    let to_owned = |v: &[&str]| v.iter().map(|s| (*s).to_string()).collect::<Vec<_>>();
    let stem = match library {
        // No argument, or the conventional "c" alias → the C runtime.
        None => return to_owned(c_runtime),
        Some(name) if name == "c" => return to_owned(c_runtime),
        Some(name) if name == "m" => {
            // libm is merged into the C runtime on both glibc and macOS;
            // prefer the versioned objects.
            let mut v = if cfg!(target_os = "macos") {
                vec!["libm.dylib".to_string()]
            } else {
                vec!["libm.so.6".to_string()]
            };
            v.extend(to_owned(c_runtime));
            if !cfg!(target_os = "macos") {
                v.push("libm.so".to_string());
            }
            return v;
        }
        Some(name) => name,
    };
    // An explicit path or already-decorated name is used verbatim.
    if is_decorated_library_name(stem) {
        return vec![stem.clone()];
    }
    // A bare stem like "sqlite3" → try the dev symlink and common runtime sonames.
    if cfg!(target_os = "macos") {
        vec![
            format!("lib{stem}.dylib"),
            format!("lib{stem}.0.dylib"),
            format!("lib{stem}.1.dylib"),
            format!("lib{stem}.2.dylib"),
        ]
    } else {
        vec![
            format!("lib{stem}.so"),
            format!("lib{stem}.so.0"),
            format!("lib{stem}.so.1"),
            format!("lib{stem}.so.2"),
        ]
    }
}

/// Whether a library-name argument already names a file rather than a bare
/// stem, so no `lib`/`.so` decoration should be applied to it.
#[cfg_attr(not(feature = "libffi"), allow(dead_code))]
pub(crate) fn is_decorated_library_name(name: &str) -> bool {
    name.contains('/')
        || name.contains('\\')
        || name.contains(".so")
        || name.contains(".dylib")
        || name.contains(".dll")
}

/// The single library file name `is native('foo', v1.2)` denotes.
///
/// The `native` trait "allows you to specify the API/ABI version"
/// (`Language/nativecall.rakudoc`), and the point of writing it is precisely
/// that the undecorated `libfoo.so` is often absent on a runtime-only system —
/// so the version, when given, selects one exact file rather than adding a
/// candidate. The version may be spelled as a `Version` literal (`v1`, whose
/// `.Str` has already dropped the `v`) or as a plain string (`'v1'`), so a
/// leading `v` and a trailing `+` are stripped defensively.
#[cfg_attr(not(feature = "libffi"), allow(dead_code))]
pub(crate) fn versioned_library_file_name(stem: &str, version: &str) -> String {
    let version = version.strip_prefix('v').unwrap_or(version);
    let version = version.strip_suffix('+').unwrap_or(version);
    if version.is_empty() || is_decorated_library_name(stem) {
        return stem.to_string();
    }
    if cfg!(target_os = "macos") {
        format!("lib{stem}.{version}.dylib")
    } else if cfg!(target_os = "windows") {
        format!("{stem}.dll")
    } else {
        format!("lib{stem}.so.{version}")
    }
}

/// The library name a `is native(...)` trait argument or a `cglobal` first
/// argument denotes, once it has been evaluated to a value.
///
/// `None` means "this process's own symbol space". An **undefined** argument is
/// the documented way to say that — `DBDish::mysql::Native` declares
/// `constant LIB = Rakudo::Internals.IS-WIN ?? 'mysql' !! Str` and `LibXML`'s
/// `Defs` declares `our $CLIB ... !! Str` for `malloc`/`memcpy`/`free` — and
/// stringifying the type object instead produced the nonsense file name
/// `lib(Str).so`.
///
/// A `(name, version)` **List** is the documented ABI-version form
/// (`my List $lib = ('foo', 'v1'); sub f is native($lib)`), used by
/// `Archive::Libarchive::Raw` as `constant LIB = ('archive', v13)`. Only this
/// layer can know the version, so it is decorated into the exact file name here.
#[cfg_attr(not(feature = "libffi"), allow(dead_code))]
pub(crate) fn library_name_from_value(v: &Value) -> Option<String> {
    if !crate::runtime::types::value_is_defined(v) {
        return None;
    }
    if let ValueView::Array(items, _) = v.view() {
        let mut it = items.iter();
        let stem = it.next()?.to_string_value();
        if stem.is_empty() {
            return None;
        }
        return Some(match it.next() {
            Some(version) => versioned_library_file_name(&stem, &version.to_string_value()),
            None => stem,
        });
    }
    let name = v.to_string_value();
    if name.is_empty() { None } else { Some(name) }
}

/// This process's own symbol space — `dlopen(NULL)`, which resolves a symbol
/// from the executable and from **every** shared object already loaded into it.
///
/// That is what `is native` with no library — or with an *undefined* one, `is
/// native(Str)` — means in Rakudo, and it is load-bearing rather than a corner
/// case: `DBDish::mysql::Native` declares its entire surface `is native(LIB)`
/// with `constant LIB = Rakudo::Internals.IS-WIN ?? 'mysql' !! Str`, having
/// dlopened the client library itself first through `NativeLibs::Loader`.
/// Resolving those symbols in `libc` instead — which is what mutsu used to do
/// for "no library" — finds nothing.
#[cfg(all(feature = "libffi", unix))]
pub(crate) fn process_library() -> &'static libloading::Library {
    use std::sync::OnceLock;
    static THIS: OnceLock<&'static libloading::Library> = OnceLock::new();
    THIS.get_or_init(|| {
        let lib: libloading::Library = libloading::os::unix::Library::this().into();
        // Leaked on purpose, like every other handle here: a dropped handle
        // would `dlclose` and invalidate every pointer obtained through it.
        Box::leak(Box::new(lib))
    })
}

/// The library a native call resolves its symbol in: the process itself when no
/// library was named, otherwise the first of the candidate file names that
/// loads.
#[cfg(feature = "libffi")]
pub(crate) fn load_declared_library(
    library: &Option<String>,
) -> Result<(&'static libloading::Library, &'static str), RuntimeError> {
    #[cfg(unix)]
    if library.as_deref().is_none_or(str::is_empty) {
        return Ok((process_library(), "this process"));
    }
    load_library_cached(&resolve_library_candidates(library))
}

/// Process-lifetime cache of dlopen'd libraries, keyed by the candidate name
/// that successfully loaded. **Loading must persist across calls**: a `Library`
/// dropped at the end of a call `dlclose`s it, and for a library that was not
/// already resident (e.g. `libsqlite3`) that unloads it — invalidating every
/// pointer the program obtained from it (a `sqlite3*` handle becomes a
/// dangling pointer, so the next call segfaults). Leaking the handle to
/// `'static` keeps each library mapped for the program's lifetime, matching
/// Rakudo's NativeCall (which never unloads).
#[cfg(feature = "libffi")]
pub(crate) fn load_library_cached(
    candidates: &[String],
) -> Result<(&'static libloading::Library, &'static str), RuntimeError> {
    use std::collections::HashMap;
    use std::sync::{Mutex, OnceLock};
    static CACHE: OnceLock<Mutex<HashMap<String, &'static libloading::Library>>> = OnceLock::new();
    let cache = CACHE.get_or_init(|| Mutex::new(HashMap::new()));
    let mut guard = cache.lock().unwrap();

    let mut last_err = String::new();
    for cand in candidates {
        if let Some(lib) = guard.get(cand) {
            // Leak the key string too so the returned name is `'static`.
            let name: &'static str = Box::leak(cand.clone().into_boxed_str());
            return Ok((lib, name));
        }
        // SAFETY: dlopen of a user-named shared library is inherently unsafe (we
        // trust the declared signature). This is the documented NativeCall
        // contract. The handle is leaked to `'static` (never dlclosed).
        match unsafe { libloading::Library::new(cand) } {
            Ok(l) => {
                let leaked: &'static libloading::Library = Box::leak(Box::new(l));
                guard.insert(cand.clone(), leaked);
                let name: &'static str = Box::leak(cand.clone().into_boxed_str());
                return Ok((leaked, name));
            }
            Err(e) => last_err = format!("{cand}: {e}"),
        }
    }
    // Match Rakudo's message shape so code that inspects the failure text works
    // (e.g. zef's `!native-library-is-installed` does
    // `.payload.starts-with("Cannot locate native library")`). `candidates[0]`
    // is the primary (unversioned) library file name.
    let primary = candidates.first().map(String::as_str).unwrap_or("");
    Err(RuntimeError::new(format!(
        "Cannot locate native library '{primary}': {last_err}"
    )))
}

/// A native call's result before it becomes a `Value`: what
/// [`raw_ffi_call`] returns while the thread is still counted blocked.
#[cfg(feature = "libffi")]
enum RawRet {
    Unit,
    Int(i64),
    Num(f64),
    Addr(usize),
    Str(*const std::ffi::c_char),
}

/// Make the libffi call for return type `ret`, touching no `Value`.
///
/// # Safety
/// `cif` must match the function at `code`, and every pointer in `args` must
/// stay valid for the call.
// Cost: O(1) plus the callee.
#[cfg(feature = "libffi")]
unsafe fn raw_ffi_call(
    cif: &libffi::middle::Cif,
    code: libffi::middle::CodePtr,
    args: &[libffi::middle::Arg],
    ret: CType,
) -> RawRet {
    // SAFETY: forwarded from this function's contract.
    unsafe {
        match ret {
            CType::Void => {
                cif.call::<()>(code, args);
                RawRet::Unit
            }
            CType::I8 => RawRet::Int(cif.call::<i8>(code, args) as i64),
            CType::I16 => RawRet::Int(cif.call::<i16>(code, args) as i64),
            CType::I32 => RawRet::Int(cif.call::<i32>(code, args) as i64),
            CType::I64 => RawRet::Int(cif.call::<i64>(code, args)),
            CType::U8 => RawRet::Int(cif.call::<u8>(code, args) as i64),
            CType::U16 => RawRet::Int(cif.call::<u16>(code, args) as i64),
            CType::U32 => RawRet::Int(cif.call::<u32>(code, args) as i64),
            CType::U64 => RawRet::Int(cif.call::<u64>(code, args) as i64),
            CType::F32 => RawRet::Num(cif.call::<f32>(code, args) as f64),
            CType::F64 => RawRet::Num(cif.call::<f64>(code, args)),
            // A CArray return is mapped to `CType::Pointer` at registration
            // (a returned `CArray[T]` has no length to reify), so it is an
            // opaque pointer here; a CStruct return (`ret_struct` set) is
            // wrapped by the caller.
            CType::Pointer | CType::CArray | CType::Buf | CType::Callback => {
                RawRet::Addr(cif.call::<usize>(code, args))
            }
            CType::Str => RawRet::Str(cif.call::<*const std::ffi::c_char>(code, args)),
        }
    }
}

/// Perform a native call, additionally returning the decoded values of `is rw`
/// numeric out-parameters as `(arg index, value)` pairs. A caller's variable
/// that arrives as a shared cell is already written in place; the returned
/// pairs let an interpreter-side call path also write back a plain `VarRef`
/// (or arg-source-named) argument, which this layer cannot reach.
///
/// `interp` is the VM making the call. It is registered for the duration of the
/// libffi call so that a `&callback (Sig)` argument's C function pointer can
/// re-enter it (ADR-0063); it is deliberately not touched between the
/// registration and the call's return, which is what makes that re-borrow the
/// only live access.
#[cfg(feature = "libffi")]
pub fn call_native_with_out_args(
    interp: &mut crate::runtime::Interpreter,
    spec: &NativeCallSpec,
    args: &[Value],
) -> Result<(Value, Vec<(usize, Value)>), RuntimeError> {
    use libffi::middle::{Arg, Cif, CodePtr, Type};

    if args.len() != spec.params.len() {
        return Err(RuntimeError::new(format!(
            "NativeCall: '{}' expects {} argument(s), got {}",
            spec.symbol,
            spec.params.len(),
            args.len()
        )));
    }

    let func_ptr: *const std::ffi::c_void = match spec.entry {
        // `nativecast(<Signature>, $ptr)`: the entry point is the address itself.
        Some(addr) if addr != 0 => addr as *const std::ffi::c_void,
        Some(_) => {
            return Err(RuntimeError::new(
                "NativeCall: cannot call through a NULL function pointer",
            ));
        }
        None => {
            let (lib, lib_name) = load_declared_library(&spec.library)?;
            unsafe {
                let sym: libloading::Symbol<*const std::ffi::c_void> =
                    lib.get(spec.symbol.as_bytes()).map_err(|e| {
                        RuntimeError::new(format!(
                            "NativeCall: symbol '{}' not found in '{lib_name}': {e}",
                            spec.symbol
                        ))
                    })?;
                // The symbol's address IS the function entry point.
                *sym.into_raw()
            }
        }
    };

    // Owners that must outlive the libffi call (boxed scalars and CStrings the
    // Arg pointers reference).
    let mut owners: Vec<ArgOwner> = Vec::with_capacity(args.len());
    let mut ffi_args: Vec<Arg> = Vec::with_capacity(args.len());
    let mut arg_types: Vec<Type> = Vec::with_capacity(args.len());

    // Arg indices whose `is rw Pointer` out-slot must be written back into the
    // caller's Pointer object after the call.
    let mut writebacks: Vec<usize> = Vec::new();
    // Arg indices holding a numeric `CArray` whose C buffer must be copied back
    // into the caller's Raku array after the call (an out-array fill).
    let mut carray_writebacks: Vec<usize> = Vec::new();

    // Arg indices holding an `is rw` numeric out-slot whose value must be
    // decoded and written back into the caller's variable after the call.
    let mut num_writebacks: Vec<usize> = Vec::new();

    for (i, (ps, v)) in spec.params.iter().zip(args.iter()).enumerate() {
        let (ty, owner) = if ps.is_rw && ps.ct == CType::Pointer {
            // `Pointer is rw`: pass `void**` — a pointer to a slot holding the
            // current address; C writes the new pointer into the slot.
            let slot = Box::new(pointer_address(v));
            writebacks.push(i);
            (Type::pointer(), ArgOwner::new_out_ptr(slot))
        } else if ps.is_rw && numeric_out_width(ps.ct).is_some() {
            // An `is rw` numeric parameter is an out-parameter: C receives a
            // `T*` and writes the result through it (libpq's
            // `PQescapeByteaConn(..., size_t *to_length)` — declared
            // `size_t $to_length is rw`). Passing the value directly hands C a
            // garbage pointer and it writes into the weeds (a segfault, when
            // lucky). The slot is seeded with the current value; the result is
            // decoded and written back into the caller's variable below.
            let resolved = resolve_arg(v);
            let seed = match ps.ct {
                CType::F32 => (crate::runtime::utils::to_float_value(&resolved).unwrap_or(0.0)
                    as f32)
                    .to_bits() as u64,
                CType::F64 => crate::runtime::utils::to_float_value(&resolved)
                    .unwrap_or(0.0)
                    .to_bits(),
                _ => crate::runtime::to_int(&resolved) as u64,
            };
            let slot = Box::new(seed as usize);
            num_writebacks.push(i);
            (Type::pointer(), ArgOwner::new_out_ptr(slot))
        } else if ps.ct == CType::Callback {
            // `&callback (Sig)`: hand C a real function pointer that re-enters
            // this VM (ADR-0063). The closure is process-lifetime, so a callee
            // that retains the pointer past this call keeps a live entry point.
            let Some(cb) = ps.callback.as_deref() else {
                return Err(RuntimeError::new(format!(
                    "NativeCall: argument {} to '{}': a callback parameter has no signature",
                    i + 1,
                    spec.symbol
                )));
            };
            let addr =
                crate::runtime::nativecall_callback::callback_code_address(cb, v).map_err(|e| {
                    RuntimeError::new(format!(
                        "NativeCall: argument {} to '{}': {}",
                        i + 1,
                        spec.symbol,
                        e.message
                    ))
                })?;
            (
                Type::pointer(),
                ArgOwner::Ptr(addr as *const std::ffi::c_void),
            )
        } else {
            // A struct object that has no C storage -- a class with no fields
            // or none NativeCall can lay out, which Rakudo refuses to compose
            // at all -- would reach the callee as NULL and be dereferenced
            // there (#11753). Refuse it with a catchable error instead.
            if ps.ct == CType::Pointer && interp.is_bodyless_struct(&resolve_arg(v)) {
                return Err(RuntimeError::new(format!(
                    "Native call expected argument {} with CStruct representation, but got a \
                     P6opaque ({})",
                    i + 1,
                    crate::value::types::what_type_name(&resolve_arg(v))
                )));
            }
            let (ty, owner) = marshal_arg(ps, v).map_err(|e| match e {
                MarshalError::Detail(msg) => RuntimeError::new(format!(
                    "NativeCall: argument {} to '{}': {msg}",
                    i + 1,
                    spec.symbol
                )),
                MarshalError::Unbox(got) => RuntimeError::new(format!(
                    "This type cannot unbox to a native integer: P6opaque, {got}"
                )),
                MarshalError::Repr(repr, got) => RuntimeError::new(format!(
                    "Native call expected argument {} with {repr} representation, but got a \
                     P6opaque ({got})",
                    i + 1
                )),
            })?;
            // A numeric CArray is backed by C memory in Raku, so any write the
            // callee performs must be reflected back into the caller's array.
            if matches!(owner, ArgOwner::CArrayNum { .. }) {
                carray_writebacks.push(i);
            }
            (ty, owner)
        };
        arg_types.push(ty);
        owners.push(owner);
    }
    // Build the Arg pointers after all owners are in place (stable addresses).
    for owner in &owners {
        ffi_args.push(owner.as_arg());
    }

    let cif = Cif::new(arg_types, ret_ffi_type(spec.ret));
    let code = CodePtr(func_ptr as *mut _);

    // Register the calling VM so a `&callback` argument's function pointer can
    // re-enter it while C is running (ADR-0063). `interp` is not touched again
    // until the guard is dropped, so the callback's re-borrow through this raw
    // pointer is the only live access to it.
    // SAFETY: the pointer is derived from the live `&mut Interpreter` and the
    // guard is dropped before `interp` is used again.
    let _interp_guard =
        unsafe { crate::runtime::nativecall_callback::InterpreterGuard::push(interp as *mut _) };

    // Registered so process exit does not run a library's `atexit` teardown
    // under this call (#14864).
    let native_gate = crate::native_exit_gate::NativeCallGuard::enter();

    // The foreign call itself runs with this thread counted blocked (MoarVM
    // marks a thread blocked around a native call): a pool worker sitting in
    // `accept`/`recv`/`connect` frees its slot so the pool grows for queued
    // tasks (ADR-0123), and counts quiescent so it cannot starve another
    // thread's stop-the-world. It does not park the reacts this thread is
    // handling events for: a `whenever` body calling `close` is still handling
    // its event (ADR-11268). Nothing inside touches a `Value`; a `&callback`
    // re-enters as a mutator (`gc::foreign_callback_mutator`).
    let raw = {
        let _blocking = crate::runtime::worker_pool::enter_foreign_call();
        // SAFETY: the CIF matches the declared signature; arg pointers outlive
        // the call via `owners`.
        crate::gc::foreign_call_quiescent(|| unsafe { raw_ffi_call(&cif, code, &ffi_args, spec.ret) })
    };
    // SAFETY: a `Str` return is a C string pointer the callee handed back,
    // read before anything else runs on this thread.
    let result = unsafe {
        match raw {
            RawRet::Unit => Value::NIL,
            RawRet::Int(i) => Value::int(i),
            RawRet::Num(n) => Value::num(n),
            RawRet::Addr(addr) => {
                let class = spec.ret_struct.as_deref().unwrap_or("Pointer");
                if addr == 0 {
                    // A NULL return is the *type object*, not a defined pointer
                    // holding 0 — that is what lets the caller's usual
                    // `die "..." unless defined($p)` guard fire (OpenSSL's
                    // `PEM_read_bio_RSAPrivateKey` reports failure this way).
                    Value::package(crate::symbol::Symbol::intern(class))
                } else {
                    match &spec.ret_struct {
                        // `--> Pointer[T]`: a typed pointer, so `.of`/`.deref`
                        // work on the result (ADR-0056 keeps `T` in an `of`
                        // attribute, not in the class name).
                        Some(class) => {
                            if crate::runtime::cstruct_layout::pointer_parameter(class).is_some() {
                                // The caller boxes the address as `$rettype`.
                                Value::int(addr as i64)
                            } else {
                                let handle = make_struct_value(class, addr);
                                let resolved: Vec<Value> = args.iter().map(resolve_arg).collect();
                                crate::runtime::cstruct_body::share_arg_body(
                                    &handle, &resolved, addr,
                                );
                                handle
                            }
                        }
                        None => Value::int(addr as i64),
                    }
                }
            }
            RawRet::Str(ptr) => {
                if ptr.is_null() {
                    Value::NIL
                } else {
                    let cstr = std::ffi::CStr::from_ptr(ptr);
                    Value::str(cstr.to_string_lossy().into_owned())
                }
            }
        }
    };

    drop(native_gate);
    drop(_interp_guard);

    // Write `is rw Pointer` out-slots back into the caller's Pointer objects.
    // The `Instance` shares its attribute cell with the caller's
    // variable, so the new address becomes visible there.
    for idx in writebacks {
        if let ArgOwner::OutPtr { slot, .. } = &owners[idx] {
            write_pointer_address(&args[idx], **slot);
        }
    }

    // Decode each `is rw` numeric out-slot (C wrote through the `T*`) and
    // write the value back into the caller's variable through its shared
    // container cell; also collect the values so an interpreter-side caller
    // can write back a plain `VarRef` argument this layer cannot reach.
    let mut out_args: Vec<(usize, Value)> = Vec::with_capacity(num_writebacks.len());
    for idx in num_writebacks {
        if let ArgOwner::OutPtr { slot, .. } = &owners[idx] {
            let raw = **slot as u64;
            let width = numeric_out_width(spec.params[idx].ct).unwrap_or(8);
            let bytes = raw.to_ne_bytes();
            let val = decode_carray_elem(spec.params[idx].ct, &bytes[..width]);
            write_scalar_back(&args[idx], val.clone());
            out_args.push((idx, val));
        }
    }

    // An empty reference array that was given one slot for the call keeps it
    // only if C wrote through it.
    for owner in &owners {
        settle_grown_slot(owner);
    }

    // Copy each numeric CArray's (possibly callee-modified) C buffer back into
    // the caller's Raku array, element by element, through the shared backing
    // node so the mutation is visible at the call site.
    for idx in carray_writebacks {
        if let ArgOwner::CArrayNum { buf, elem, .. } = &owners[idx]
            && let Some(arr) = resolve_array_value(&args[idx])
        {
            let sz = carray_elem_size(*elem);
            arr.with_array_inplace(|data, _kind| {
                for (i, cell) in data.live_mut().iter_mut().enumerate() {
                    let off = i * sz;
                    if off + sz <= buf.len() {
                        *cell = decode_carray_elem(*elem, &buf[off..off + sz]);
                    }
                }
            });
        }
    }

    // A `Buf`/`Blob` out-buffer needs no writeback: C wrote into the object's
    // own storage (ADR-0015 P2). This is the sync point that used to be needed
    // and the one that could not exist for a pointer C merely retained.

    Ok((result, out_args))
}

/// Words in the block [`native_object_where`] hands out. The payload sits in
/// word 0; the rest are zero so a binding that probes a few words past it reads
/// its own memory rather than faulting.
const WHERE_BLOCK_WORDS: usize = 16;

/// The address of a small, readable block whose first word holds `payload` —
/// what `.WHERE` returns for a NativeCall `Pointer`.
///
/// mutsu's values are unboxed and have no pinnable address, so `.WHERE` is
/// normally derived from the object's identity (see
/// `builtins::methods_0arg::dispatch_core_coerce`). That is fine until a binding
/// *dereferences* it: `MoarVM::Guts::REPRs` builds a `Pointer` holding a known
/// sentinel, reads `.WHERE` as an array of machine words, and scans for the
/// sentinel to learn how far into an object its payload lives. Handing it a hash
/// would make it read wild memory.
///
/// So mutsu materialises the payload for real, and the answer the probe gets is
/// **0**: mutsu's `.WHERE` points straight at the payload, with no object header
/// in front of it. That is the contract, and it is the one a future
/// representation change should keep.
///
/// Blocks are memoised by payload, so repeated `.WHERE` on equal pointers is
/// allocation-free and the arena stays bounded by the number of distinct pointer
/// values a program probes. Because the block's content *is* its key, two
/// `Pointer` objects with the same address share one block — an identity
/// distinction Rakudo would make and mutsu does not. Nothing reads `.WHERE` for
/// object identity (that is `.WHICH`), and the alternative is an unbounded leak.
pub(crate) fn native_object_where(payload: usize) -> usize {
    use std::collections::HashMap;
    use std::sync::{Mutex, OnceLock};
    static BLOCKS: OnceLock<Mutex<HashMap<usize, usize>>> = OnceLock::new();
    let mut blocks = BLOCKS
        .get_or_init(|| Mutex::new(HashMap::new()))
        .lock()
        .unwrap_or_else(|e| e.into_inner());
    *blocks.entry(payload).or_insert_with(|| {
        let mut block = vec![0usize; WHERE_BLOCK_WORDS];
        block[0] = payload;
        // Leaked on purpose: the address must stay valid for the rest of the
        // process, since C code may hold it. The memo bounds how many there are.
        Box::leak(block.into_boxed_slice()).as_ptr() as usize
    })
}

/// Wrap a native pointer as an instance of `class` — a user-declared
/// `is repr('CStruct')` class (an opaque native handle, e.g. `SSL_CTX`) or the
/// builtin `Pointer`. The address is carried in an `address` attribute so it
/// round-trips as a `void*` when passed back to another native call
/// ([`value_c_address`] reads it). A NULL address becomes the class's type
/// object (undefined) so `.defined` / boolean checks — the OpenSSL binding's
/// `try {...} || try {...}` fallback pattern — behave like Rakudo, where a null
/// CStruct return is a type object.
/// The `[T]` a typed `Pointer[T]` object should display, or `None` for a plain
/// `Pointer` (and for anything that is not a `Pointer` at all).
///
/// ADR-0056 keeps the parameterisation in an `of` attribute rather than in the
/// class name, so that every `Pointer` method and the marshalling layer's
/// `address` read keep working on a typed pointer. The consequence is that the
/// human-facing name has to re-attach it: `.^name` does, and the prelude's
/// `gist`/`raku` are written in terms of `.^name`, so all three agree.
pub(crate) fn pointer_display_suffix(target: &Value) -> Option<String> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if crate::qualified::last_segment(class_name) != crate::sym!("Pointer") {
        return None;
    }
    let of = attributes.as_map().get("of").map(|v| match v.view() {
        ValueView::Package(n) => n.resolve(),
        _ => v.to_string_value(),
    })?;
    if of.is_empty() {
        return None;
    }
    Some(format!("[{}]", crate::value::user_facing_type_name(&of)))
}

pub(crate) fn make_native_handle(class: &str, addr: usize) -> Value {
    if addr == 0 {
        return Value::package(crate::symbol::Symbol::intern(class));
    }
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("address".to_string(), Value::int(addr as i64));
    Value::make_instance(crate::symbol::Symbol::intern(class), attrs)
}

#[cfg(feature = "libffi")]
fn make_struct_value(class: &str, addr: usize) -> Value {
    make_native_handle(class, addr)
}

/// Read the C address a value carries: a `Pointer`/CStruct handle's `address`
/// attribute, a bare integer, or 0 for Nil / anything else. Unwraps a `Scalar`
/// / `ContainerRef` / `VarRef` container first.
pub(crate) fn value_c_address(v: &Value) -> usize {
    match v.view() {
        ValueView::Int(i) => i as usize,
        ValueView::Instance {
            attributes,
            class_name,
            ..
        } => match attributes.as_map().get("address").map(Value::view) {
            Some(ValueView::Int(i)) => i as usize,
            // A native-backed `CArray[T]` carries no `address` attribute: it
            // *owns* its storage, and the pointer C gets is that storage
            // (ADR-0015 P3). This is what `nativecast(Pointer[uint16], $carray)`
            // reinterprets — `NativeHelpers::Pointer`'s whole test file walks the
            // result with `.succ`/`.deref`.
            _ if crate::value::value_carray::is_native_carray_class(&class_name.resolve()) => {
                crate::value::value_carray::carray_storage_address(&attributes).unwrap_or(0)
            }
            // A `Blob`/`Buf` is the storage `marshal_arg` hands C for a `Buf`
            // parameter, so `nativecast(Pointer, $blob)` is that address
            // (empty storage stays NULL).
            _ => crate::value::value_buf::buf_storage_node(&attributes)
                .filter(|node| !node.bytes.is_empty())
                .map_or(0, |node| node.bytes.as_ptr() as usize),
        },
        ValueView::Array(data, _) => data.native_storage_address().unwrap_or(0),
        ValueView::Scalar(inner) => value_c_address(inner),
        ValueView::Mixin(inner, _) => value_c_address(inner),
        ValueView::ContainerRef(cell) => cell.lock().ok().map(|g| value_c_address(&g)).unwrap_or(0),
        ValueView::VarRef { value, .. } => value_c_address(value),
        _ => 0,
    }
}

/// Whether `v` is a value that can never carry a C address: a `Str`, `Num`,
/// `Bool`, rational or a `Failure`. `nqp::unbox_i` refuses these instead of
/// answering the address 0 (#16420).
// Cost: O(1).
pub(crate) fn is_non_address_value(v: &Value) -> bool {
    match v.view() {
        ValueView::Str(_)
        | ValueView::Num(_)
        | ValueView::Bool(_)
        | ValueView::Rat(..)
        | ValueView::FatRat(..)
        | ValueView::BigRat(..) => true,
        ValueView::Instance { class_name, .. } => crate::value::failure_class::is_failure_class(class_name),
        _ => false,
    }
}

/// Read the C address carried by a NativeCall argument. (An `is rw` argument
/// arrives as a `VarRef` carrying the bound variable's current value, which
/// [`value_c_address`] unwraps along with `Scalar` / `ContainerRef`.)
#[cfg(feature = "libffi")]
fn pointer_address(v: &Value) -> usize {
    value_c_address(v)
}

/// The byte width C writes through an `is rw` numeric out-parameter of the
/// given type, or `None` for a non-numeric type (which is not an out-slot).
#[cfg(feature = "libffi")]
fn numeric_out_width(ct: CType) -> Option<usize> {
    match ct {
        CType::I8 | CType::U8 => Some(1),
        CType::I16 | CType::U16 => Some(2),
        CType::I32 | CType::U32 | CType::F32 => Some(4),
        CType::I64 | CType::U64 | CType::F64 => Some(8),
        CType::Void
        | CType::Str
        | CType::Pointer
        | CType::CArray
        | CType::Buf
        | CType::Callback => None,
    }
}

/// Write an `is rw` numeric out-parameter's result back into the caller's
/// variable, through its shared `ContainerRef` cell (a `$`-variable argument
/// arrives wrapped in one). A non-container argument (a literal) has nowhere
/// to write back to and is silently skipped, like Rakudo.
#[cfg(feature = "libffi")]
fn write_scalar_back(v: &Value, new_val: Value) {
    match v.view() {
        ValueView::ContainerRef(cell) => {
            if let Ok(mut g) = cell.lock() {
                *g = new_val;
            }
        }
        ValueView::Scalar(inner) => write_scalar_back(inner, new_val),
        ValueView::VarRef { value, .. } => write_scalar_back(value, new_val),
        _ => {}
    }
}

/// Write a resolved C address back into a `Pointer` object's `address`
/// attribute (in place, through the shared attribute cell). Unwraps a `Scalar`
/// / `ContainerRef` container so a `$`-variable out-argument updates the
/// caller's object.
#[cfg(feature = "libffi")]
fn write_pointer_address(v: &Value, addr: usize) {
    match v.view() {
        ValueView::Instance { attributes, .. } => {
            attributes.insert("address".to_string(), Value::int(addr as i64));
        }
        ValueView::Scalar(inner) => write_pointer_address(inner, addr),
        // A typed `Pointer[T]` is a mixin around the Pointer instance.
        ValueView::Mixin(inner, _) => write_pointer_address(inner, addr),
        ValueView::ContainerRef(cell) => {
            if let Ok(g) = cell.lock() {
                write_pointer_address(&g, addr);
            }
        }
        ValueView::VarRef { value, .. } => write_pointer_address(value, addr),
        _ => {}
    }
}

/// Backing storage for one marshalled argument; keeps owned data alive for the
/// duration of the libffi call.
#[cfg(feature = "libffi")]
enum ArgOwner {
    I8(i8),
    I16(i16),
    I32(i32),
    I64(i64),
    U8(u8),
    U16(u16),
    U32(u32),
    U64(u64),
    F32(f32),
    F64(f64),
    Ptr(*const std::ffi::c_void),
    /// A C string (kept alive only to back the pointer) plus the `char*` handed
    /// to libffi. The `CString` field is never read directly — it is an RAII
    /// keep-alive for the buffer the pointer references.
    CStr(
        #[allow(dead_code)] std::ffi::CString,
        *const std::ffi::c_char,
    ),
    /// An `is rw Pointer` out-parameter (`void**`): `slot` holds the address
    /// (C writes the new pointer here), `slot_ptr` is the `void**` value handed
    /// to libffi (the address of `slot`).
    OutPtr {
        slot: Box<usize>,
        slot_ptr: *mut std::ffi::c_void,
    },
    /// A numeric `CArray[T]`: `buf` is the contiguous element buffer (heap, so
    /// its address is stable across the move into `owners`); `data_ptr` is the
    /// `T*` handed to libffi. `elem` is the element C type (for writeback).
    CArrayNum {
        buf: Vec<u8>,
        data_ptr: *const std::ffi::c_void,
        elem: CType,
    },
    /// A `Blob` / `Buf` byte buffer (`void*`): `data_ptr` points straight at the
    /// Raku object's own element storage, so a callee that writes into it — an
    /// out-buffer such as `SSL_read` — is writing into the `Buf` itself and
    /// there is nothing to copy back.
    ///
    /// `node` is the storage node, held here purely to keep that allocation
    /// alive for the duration of the call. It is `None` only when the argument
    /// is not a buffer instance (a type object, say), and then the empty
    /// fallback `buf` backs the pointer instead.
    BufBytes {
        #[allow(dead_code)]
        node: Option<crate::gc::Gc<crate::value::BufData>>,
        #[allow(dead_code)]
        buf: Vec<u8>,
        data_ptr: *const std::ffi::c_void,
        /// The storage was empty and got one zeroed reference slot for this
        /// call (an out-parameter, #15985): after the call the slot stays only
        /// if C wrote an address through it.
        grown_slot: bool,
    },
    /// A `CArray[Str]` (`char**`): `strings` keeps the NUL-terminated buffers
    /// alive, `ptrs` is the NULL-terminated `char*` array, `data_ptr` is the
    /// `char**` handed to libffi (the address of the first `char*`).
    CArrayStr {
        #[allow(dead_code)]
        strings: Vec<std::ffi::CString>,
        #[allow(dead_code)]
        ptrs: Vec<*const std::ffi::c_char>,
        data_ptr: *const std::ffi::c_void,
    },
}

#[cfg(feature = "libffi")]
impl ArgOwner {
    /// Build an out-pointer owner. `slot_ptr` points at the heap-allocated
    /// `slot`; the `Box` keeps that allocation stable across the move into the
    /// `owners` vector, so the pointer remains valid for the call.
    fn new_out_ptr(mut slot: Box<usize>) -> ArgOwner {
        let slot_ptr: *mut std::ffi::c_void = (slot.as_mut() as *mut usize).cast();
        ArgOwner::OutPtr { slot, slot_ptr }
    }

    fn as_arg(&self) -> libffi::middle::Arg<'_> {
        use libffi::middle::arg;
        match self {
            ArgOwner::I8(v) => arg(v),
            ArgOwner::I16(v) => arg(v),
            ArgOwner::I32(v) => arg(v),
            ArgOwner::I64(v) => arg(v),
            ArgOwner::U8(v) => arg(v),
            ArgOwner::U16(v) => arg(v),
            ArgOwner::U32(v) => arg(v),
            ArgOwner::U64(v) => arg(v),
            ArgOwner::F32(v) => arg(v),
            ArgOwner::F64(v) => arg(v),
            ArgOwner::Ptr(p) => arg(p),
            ArgOwner::CStr(_, p) => arg(p),
            ArgOwner::OutPtr { slot_ptr, .. } => arg(slot_ptr),
            ArgOwner::CArrayNum { data_ptr, .. } => arg(data_ptr),
            ArgOwner::BufBytes { data_ptr, .. } => arg(data_ptr),
            ArgOwner::CArrayStr { data_ptr, .. } => arg(data_ptr),
        }
    }
}

/// Unwrap a native-call argument to its underlying scalar value: a `$`-variable
/// argument arrives wrapped in a `Scalar` / `ContainerRef`, or — when bound to a
/// parameter — in an `is rw`-style varref `Capture`. Without this, `to_int` /
/// `to_string_value` on the wrapper yields garbage (a `Capture` coerces to 0),
/// so a `Pointer`/int held in a variable would be passed as 0.
#[cfg(feature = "libffi")]
fn resolve_arg(v: &Value) -> Value {
    // A CArray element bound to a variable (`my $fd := $carray[1]`) is an
    // `IntPosRef`-style reference; the call takes the element it addresses.
    if let Some(element) = crate::runtime::native_pos_ref::fetch_native_pos_ref(v) {
        return element;
    }
    match v.view() {
        ValueView::Scalar(inner) => resolve_arg(inner),
        ValueView::ContainerRef(cell) => cell.lock().map(|g| resolve_arg(&g)).unwrap_or(Value::NIL),
        ValueView::VarRef { value, .. } => resolve_arg(value),
        _ => v.clone(),
    }
}

/// Unwrap a native-call argument to the underlying `Array` value (sharing the
/// same GC backing node), unwrapping a `Scalar` / `ContainerRef` / `VarRef`
/// container first. Used to write a numeric CArray's buffer back into the
/// caller's array in place.
#[cfg(feature = "libffi")]
fn resolve_array_value(v: &Value) -> Option<Value> {
    match v.view() {
        ValueView::Array(..) => Some(v.clone()),
        ValueView::Scalar(inner) => resolve_array_value(inner),
        ValueView::ContainerRef(cell) => cell.lock().ok().and_then(|g| resolve_array_value(&g)),
        ValueView::VarRef { value, .. } => resolve_array_value(value),
        _ => None,
    }
}

/// The C element type recorded on a `CArray` *value* (`CArray[int32].new` tags
/// the array's container metadata with `int32`). Used for an unparameterized
/// `CArray` parameter, whose signature does not say what the elements are.
#[cfg(feature = "libffi")]
fn carray_value_elem_type(v: &Value) -> Option<CType> {
    let arr = resolve_array_value(v)?;
    let name = match arr.view() {
        ValueView::Array(items, ..) => items.value_type.clone()?,
        _ => return None,
    };
    CType::from_type_name(&name)
}

/// The size in bytes of one `CArray[T]` element for a scalar C element type.
/// Whether a `CArray` element is a pointer to something (a nested `CArray`, a
/// `Pointer`) rather than a number.
#[cfg(feature = "libffi")]
fn is_reference_elem(elem: CType) -> bool {
    matches!(elem, CType::CArray | CType::Pointer)
}

#[cfg(feature = "libffi")]
fn carray_elem_size(elem: CType) -> usize {
    match elem {
        CType::I8 | CType::U8 => 1,
        CType::I16 | CType::U16 => 2,
        CType::I32 | CType::U32 | CType::F32 => 4,
        CType::I64 | CType::U64 | CType::F64 => 8,
        // A pointer-sized element (`Pointer`); Str is handled separately.
        CType::Pointer
        | CType::Str
        | CType::CArray
        | CType::Buf
        | CType::Void
        | CType::Callback => std::mem::size_of::<usize>(),
    }
}

/// Encode one Raku value into `dst` (exactly `carray_elem_size(elem)` bytes) as
/// a native-endian C scalar of the given element type.
#[cfg(feature = "libffi")]
fn encode_carray_elem(elem: CType, v: &Value, dst: &mut [u8]) {
    let int = crate::runtime::to_int(v);
    let num = crate::runtime::utils::to_float_value(v).unwrap_or(0.0);
    match elem {
        CType::I8 | CType::U8 => dst.copy_from_slice(&(int as u8).to_ne_bytes()),
        CType::I16 | CType::U16 => dst.copy_from_slice(&(int as u16).to_ne_bytes()),
        CType::I32 | CType::U32 => dst.copy_from_slice(&(int as u32).to_ne_bytes()),
        CType::I64 | CType::U64 => dst.copy_from_slice(&(int as u64).to_ne_bytes()),
        CType::F32 => dst.copy_from_slice(&(num as f32).to_ne_bytes()),
        CType::F64 => dst.copy_from_slice(&num.to_ne_bytes()),
        CType::Pointer
        | CType::Str
        | CType::CArray
        | CType::Buf
        | CType::Void
        | CType::Callback => dst.copy_from_slice(&(int as usize).to_ne_bytes()),
    }
}

/// Decode one C scalar element (native-endian bytes in `src`) back into a Raku
/// value. Integer elements become `Int`, float elements become `Num`.
#[cfg(feature = "libffi")]
fn decode_carray_elem(elem: CType, src: &[u8]) -> Value {
    fn arr<const N: usize>(src: &[u8]) -> [u8; N] {
        let mut a = [0u8; N];
        a.copy_from_slice(&src[..N]);
        a
    }
    match elem {
        CType::I8 => Value::int(i8::from_ne_bytes(arr(src)) as i64),
        CType::U8 => Value::int(u8::from_ne_bytes(arr(src)) as i64),
        CType::I16 => Value::int(i16::from_ne_bytes(arr(src)) as i64),
        CType::U16 => Value::int(u16::from_ne_bytes(arr(src)) as i64),
        CType::I32 => Value::int(i32::from_ne_bytes(arr(src)) as i64),
        CType::U32 => Value::int(u32::from_ne_bytes(arr(src)) as i64),
        CType::I64 => Value::int(i64::from_ne_bytes(arr(src))),
        CType::U64 => Value::int(u64::from_ne_bytes(arr::<8>(src)) as i64),
        CType::F32 => Value::num(f32::from_ne_bytes(arr(src)) as f64),
        CType::F64 => Value::num(f64::from_ne_bytes(arr(src))),
        CType::Pointer
        | CType::Str
        | CType::CArray
        | CType::Buf
        | CType::Void
        | CType::Callback => Value::int(usize::from_ne_bytes(arr(src)) as i64),
    }
}

#[cfg(feature = "libffi")]
fn marshal_arg(
    ps: &ParamSpec,
    raw: &Value,
) -> Result<(libffi::middle::Type, ArgOwner), MarshalError> {
    use libffi::middle::Type;
    if ps.ct == CType::CArray {
        return marshal_carray_arg(ps, raw);
    }
    let ct = ps.ct;
    let resolved = resolve_arg(raw);
    let v = &resolved;
    // `Bool` unboxes to 1/0 in a native integer slot (it `does Int`), which is
    // how `True` reaches a C `_Bool`/`int` parameter. Without this it went
    // through `to_int`'s catch-all and every `Bool` argument arrived as 0.
    let int = || {
        crate::runtime::to_int(&crate::runtime::native_types::unbox_enum_to_native_int(
            v.clone(),
        ))
    };
    let num = || crate::runtime::utils::to_float_value(v).unwrap_or(0.0);
    Ok(match ct {
        CType::I8 => (Type::i8(), ArgOwner::I8(int() as i8)),
        CType::I16 => (Type::i16(), ArgOwner::I16(int() as i16)),
        CType::I32 => (Type::i32(), ArgOwner::I32(int() as i32)),
        CType::I64 => (Type::i64(), ArgOwner::I64(int())),
        CType::U8 => (Type::u8(), ArgOwner::U8(int() as u8)),
        CType::U16 => (Type::u16(), ArgOwner::U16(int() as u16)),
        CType::U32 => (Type::u32(), ArgOwner::U32(int() as u32)),
        CType::U64 => (Type::u64(), ArgOwner::U64(int() as u64)),
        CType::F32 => (Type::f32(), ArgOwner::F32(num() as f32)),
        CType::F64 => (Type::f64(), ArgOwner::F64(num())),
        CType::Pointer => {
            // A by-value `Pointer` passes its current address as `void*`. A
            // defined plain value (a `Str`, a `Num`, a `Hash`) carries no
            // address at all: rakudo refuses it, and passing NULL in its place
            // let a callee that reads its argument crash (#11529).
            if crate::runtime::types::value_is_defined(v)
                && !matches!(
                    v.view(),
                    ValueView::Int(_)
                        | ValueView::Instance { .. }
                        | ValueView::Mixin(..)
                        | ValueView::Array(..)
                )
            {
                return Err(MarshalError::Unbox(crate::value::types::what_type_name(v)));
            }
            let addr = pointer_address(v) as *const std::ffi::c_void;
            (Type::pointer(), ArgOwner::Ptr(addr))
        }
        CType::Str => {
            // An UNDEFINED `Str` argument (`Nil`, `Str`, any type object) is a
            // NULL `char*`, as in Rakudo. Stringifying it instead handed C a
            // pointer to a 1-byte buffer, and a callee that treats the argument
            // as a caller-provided output buffer then wrote past it and
            // corrupted the heap: OpenSSL's `ERR_error_string($e, Nil)` — where
            // NULL means "use your own static buffer" — writes up to 256 bytes
            // and aborted mutsu with "realloc(): invalid next size".
            if let Some(addr) = crate::runtime::cstr_repr::cstr_repr_address(v) {
                // An `explicitly-manage`d string -- a `CStr`-REPR object, or a
                // `Str` that did upstream's `ExplicitlyManagedString` (its
                // `cstr` is one): hand C the leaked buffer itself, so a callee
                // that RETAINS the pointer keeps seeing live memory after the
                // call returns.
                (
                    Type::pointer(),
                    ArgOwner::Ptr(addr as *const std::ffi::c_void),
                )
            } else if !crate::runtime::types::value_is_defined(v) {
                (Type::pointer(), ArgOwner::Ptr(std::ptr::null()))
            } else {
                let s = v.to_string_value();
                let cstr = std::ffi::CString::new(s)
                    .map_err(|_| "Str argument contains an embedded NUL byte".to_string())?;
                let ptr = cstr.as_ptr();
                (Type::pointer(), ArgOwner::CStr(cstr, ptr))
            }
        }
        CType::Buf => {
            // A `Blob`/`Buf` is passed as a `void*` **to its own storage**
            // (ADR-0015 P2). Nothing is copied in and nothing is copied back:
            // the bytes C reads and writes are the Raku object's bytes, so a
            // callee that fills an out-buffer needs no sync point, and one that
            // retains the pointer (OpenSSL's `BIO_new_mem_buf` builds a memory
            // BIO *over* the caller's bytes) keeps seeing live memory for as
            // long as the Raku object is alive.
            match buf_storage_node(v) {
                Some(node) => (Type::pointer(), storage_arg(node)),
                // An undefined argument (a `Blob` type object, Nil) is a NULL
                // pointer, as in Rakudo.
                None if !crate::runtime::types::value_is_defined(v) => {
                    (Type::pointer(), ArgOwner::Ptr(std::ptr::null()))
                }
                // Anything else defined is not a buffer: refuse it (#11529)
                // rather than hand C a dangling pointer to an empty block.
                None => return Err(not_representable("VMArray", v)),
            }
        }
        CType::Void => return Err("a parameter cannot have type void".to_string().into()),
        // Routed to `callback_arg_owner` before `marshal_arg` is reached (it
        // needs the interpreter, which this function does not have).
        CType::Callback => {
            return Err("a callback parameter is marshalled earlier"
                .to_string()
                .into());
        }
        // Routed to `marshal_carray_arg` above; unreachable here.
        CType::CArray => return marshal_carray_arg(ps, raw),
    })
}

/// A `Blob`/`Buf` or native-backed `CArray` argument passed as a `void*` **to
/// its own storage** (ADR-0015 P2/P3): nothing is copied in and nothing is
/// copied back, so a callee that fills it needs no sync point and one that
/// retains the pointer keeps seeing live memory. Empty storage is a NULL
/// pointer, as in MoarVM: an empty allocation's pointer is dangling, not an
/// address C may be given (#11529).
#[cfg(feature = "libffi")]
fn storage_arg(node: crate::gc::Gc<crate::value::BufData>) -> ArgOwner {
    if node.bytes.is_empty() {
        return ArgOwner::Ptr(std::ptr::null());
    }
    // SAFETY: audited aliased in-place container write (see
    // `value::aliased_mut`) — this is the pointer C writes through, and the
    // `node` held in the owner keeps the allocation alive for at least the
    // duration of the call. No Rust borrow into the buffer is live across it.
    let data_ptr = unsafe { crate::value::gc_contents_mut(&node) }
        .bytes
        .as_mut_ptr();
    ArgOwner::BufBytes {
        node: Some(node),
        buf: Vec::new(),
        data_ptr: data_ptr as *const std::ffi::c_void,
        grown_slot: false,
    }
}

/// The owner for an EMPTY array of references (`CArray[CArray[uint8]].new`)
/// handed to C: its storage gets one zeroed pointer slot C can write through,
/// as Rakudo's reference-element storage has (a NULL here crashed the callee,
/// #15985). [`settle_grown_slot`] takes the slot back after the call if C left
/// it zero.
#[cfg(feature = "libffi")]
fn grown_slot_arg(node: crate::gc::Gc<crate::value::BufData>) -> ArgOwner {
    // SAFETY: audited aliased in-place container write (see
    // `value::aliased_mut`); the `node` held in the owner keeps the allocation
    // alive for the call and no Rust borrow into the buffer is live across it.
    let data = unsafe { crate::value::gc_contents_mut(&node) };
    data.bytes.resize(std::mem::size_of::<usize>(), 0);
    let data_ptr = data.bytes.as_mut_ptr();
    ArgOwner::BufBytes {
        node: Some(node),
        buf: Vec::new(),
        data_ptr: data_ptr as *const std::ffi::c_void,
        grown_slot: true,
    }
}

/// After the call: an empty reference array whose one slot C never wrote is
/// empty again (`elems` stays 0); a written slot is the array's element.
#[cfg(feature = "libffi")]
fn settle_grown_slot(owner: &ArgOwner) {
    if let ArgOwner::BufBytes {
        node: Some(node),
        grown_slot: true,
        ..
    } = owner
        && node.bytes.iter().all(|b| *b == 0)
    {
        // SAFETY: as `grown_slot_arg`; the call has returned.
        unsafe { crate::value::gc_contents_mut(node) }.bytes.clear();
    }
}

/// Why an argument could not be marshalled.
#[cfg(feature = "libffi")]
#[derive(Debug)]
enum MarshalError {
    /// A detail the caller prefixes with the argument position and routine.
    Detail(String),
    /// The argument's representation is not one the parameter can take:
    /// (the parameter's REPR, the argument's type name).
    Repr(&'static str, String),
    /// A `Pointer` parameter was handed a value with no address: the
    /// argument's type name.
    Unbox(String),
}

#[cfg(feature = "libffi")]
impl From<String> for MarshalError {
    fn from(detail: String) -> Self {
        MarshalError::Detail(detail)
    }
}

/// Rakudo's refusal of an argument whose representation the parameter cannot
/// take (`Native call expected argument 2 with CArray representation, but got
/// a P6opaque (Str)`).
#[cfg(feature = "libffi")]
fn not_representable(repr: &'static str, v: &Value) -> MarshalError {
    MarshalError::Repr(repr, crate::value::types::what_type_name(&resolve_arg(v)))
}

/// The storage node of a `Blob`/`Buf` native-call argument — the contiguous
/// bytes C is handed a pointer into. Unwraps any `Scalar`/`ContainerRef`/
/// `VarRef` container first (a `$`-variable argument arrives wrapped).
///
/// `None` for anything that is not a buffer instance: an undefined argument
/// then passes NULL, and a defined one is refused.
#[cfg(feature = "libffi")]
fn buf_storage_node(v: &Value) -> Option<crate::gc::Gc<crate::value::BufData>> {
    match v.view() {
        ValueView::Array(data, _) => data.native_storage_node(),
        ValueView::Instance { attributes, .. } => {
            crate::value::value_buf::buf_storage_node(&attributes)
        }
        ValueView::Scalar(inner) => buf_storage_node(inner),
        // An object with roles mixed in -- upstream NativeCall's `CArray[T]`
        // is an instance of a `.^mixin` type -- keeps its storage on the
        // instance it wraps.
        ValueView::Mixin(inner, _) => buf_storage_node(inner),
        ValueView::ContainerRef(cell) => cell.lock().ok().and_then(|g| buf_storage_node(&g)),
        ValueView::VarRef { value, .. } => buf_storage_node(value),
        _ => None,
    }
}

/// Marshal a `CArray[T]` argument: a Raku array of elements becomes a
/// contiguous C buffer (`T*`), or a `char**` (NULL-terminated) for
/// `CArray[Str]`. A null/Any argument becomes a null pointer.
#[cfg(feature = "libffi")]
fn marshal_carray_arg(
    ps: &ParamSpec,
    raw: &Value,
) -> Result<(libffi::middle::Type, ArgOwner), MarshalError> {
    use libffi::middle::Type;
    // An UNDEFINED argument (a type object / Nil) for a `CArray[T]` parameter
    // is a genuine NULL, as in Rakudo. Handing over a pointer to an empty
    // buffer instead is fatal for callees that branch on NULL-ness: libpq's
    // `PQexecPrepared(..., paramLengths, paramFormats, ...)` treats a non-NULL
    // `paramFormats` as "per-parameter format array" and reads nParams entries
    // from it — DBDish::Pg passes `Null` (a Pointer type object) for both.
    {
        let resolved = resolve_arg(raw);
        if !crate::runtime::types::value_is_defined(&resolved) {
            return Ok((Type::pointer(), ArgOwner::Ptr(std::ptr::null())));
        }
    }
    // A native-backed `CArray[T]` is passed as a `void*` **to its own element
    // storage** (ADR-0015 P3), exactly as a `Blob`/`Buf` is under P2: nothing is
    // copied in and nothing is copied back, so a callee that fills the array
    // needs no sync point and one that retains the pointer keeps seeing live
    // memory. The copy this replaces was correct only for a callee that wrote
    // *during* the call — `NativeHelpers::Blob`'s `carray-from-blob(:managed)`
    // `memcpy`s into `BODY_OF(arr).storage` afterwards, with no call boundary at
    // which a copy could have been synced back.
    //
    // A `Buf` handed to a `CArray[T]` parameter lands here too, and handing over
    // its storage is equally right — the copy path could not see one at all and
    // passed an empty buffer.
    if let Some(node) = buf_storage_node(&resolve_arg(raw)) {
        // An EMPTY array of references (`CArray[CArray[uint8]].new`) has no
        // memory C could write through: it gets one slot (#15985).
        if node.bytes.is_empty() && ps.elem.is_some_and(is_reference_elem) {
            return Ok((Type::pointer(), grown_slot_arg(node)));
        }
        return Ok((Type::pointer(), storage_arg(node)));
    }
    // An unmanaged CArray (a `nativecast` view of C memory) is its address.
    if let Some(addr) = crate::runtime::unmanaged_carray_address(&resolve_arg(raw)) {
        return Ok((Type::pointer(), ArgOwner::Ptr(addr as *const std::ffi::c_void)));
    }
    // Anything else that is defined is not an array C can be handed: refuse it
    // (#11529). Building an empty per-call buffer for it instead passed C a
    // dangling non-NULL pointer, and a callee that read through it crashed.
    // Checked before the element type, which such an argument cannot supply.
    let Some(arr) = resolve_array_value(raw) else {
        return Err(not_representable("CArray", raw));
    };
    // An unparameterized `CArray` parameter carries no element type in the
    // signature, so take it from the argument itself (`CArray[int32].new` tags
    // the array with its element type).
    let list = arr
        .with_array_inplace(|data, _| data.items().to_vec())
        .unwrap_or_default();
    let elem = match ps.elem.or_else(|| carray_value_elem_type(raw)) {
        Some(elem) => elem,
        // An untyped `CArray.new` has neither elements nor an element type:
        // its storage is empty, which C sees as NULL (as MoarVM's does).
        None if list.is_empty() => return Ok((Type::pointer(), ArgOwner::Ptr(std::ptr::null()))),
        None => return Err("CArray parameter is missing its element type".to_string().into()),
    };

    if elem == CType::Str {
        let mut strings = Vec::with_capacity(list.len());
        let mut ptrs: Vec<*const std::ffi::c_char> = Vec::with_capacity(list.len() + 1);
        for item in &list {
            // An undefined element (a `Str` type object / Nil) is a NULL
            // `char*`, same as an undefined `Str` argument. Libpq's
            // `PQconnectdbParams` key/value arrays are terminated exactly this
            // way (`$keys[$i] = Str`); stringifying instead sent "(Str)" as a
            // connection option.
            let resolved = resolve_arg(item);
            if !crate::runtime::types::value_is_defined(&resolved) {
                ptrs.push(std::ptr::null());
                continue;
            }
            let s = resolved.to_string_value();
            let cstr = std::ffi::CString::new(s)
                .map_err(|_| "CArray[Str] element contains an embedded NUL byte".to_string())?;
            ptrs.push(cstr.as_ptr());
            strings.push(cstr);
        }
        // C `char**` arrays are conventionally NULL-terminated.
        ptrs.push(std::ptr::null());
        let data_ptr = ptrs.as_ptr() as *const std::ffi::c_void;
        return Ok((
            Type::pointer(),
            ArgOwner::CArrayStr {
                strings,
                ptrs,
                data_ptr,
            },
        ));
    }

    let sz = carray_elem_size(elem);
    let slots = list.len();
    let mut buf = vec![0u8; slots * sz];
    for (i, item) in list.iter().enumerate() {
        encode_carray_elem(elem, item, &mut buf[i * sz..(i + 1) * sz]);
    }
    // An empty array is a NULL pointer, as MoarVM's empty storage is: an empty
    // `Vec`'s pointer is dangling, not a valid address.
    let data_ptr = if buf.is_empty() {
        std::ptr::null()
    } else {
        buf.as_ptr() as *const std::ffi::c_void
    };
    Ok((
        Type::pointer(),
        ArgOwner::CArrayNum {
            buf,
            data_ptr,
            elem,
        },
    ))
}

#[cfg(feature = "libffi")]
fn ret_ffi_type(ct: CType) -> libffi::middle::Type {
    use libffi::middle::Type;
    match ct {
        CType::Void => Type::void(),
        CType::I8 => Type::i8(),
        CType::I16 => Type::i16(),
        CType::I32 => Type::i32(),
        CType::I64 => Type::i64(),
        CType::U8 => Type::u8(),
        CType::U16 => Type::u16(),
        CType::U32 => Type::u32(),
        CType::U64 => Type::u64(),
        CType::F32 => Type::f32(),
        CType::F64 => Type::f64(),
        CType::Str | CType::Pointer | CType::CArray | CType::Buf | CType::Callback => {
            Type::pointer()
        }
    }
}

/// Stub used when the `libffi` feature is disabled (e.g. wasm builds).
#[cfg(not(feature = "libffi"))]
pub fn call_native_with_out_args(
    _interp: &mut crate::runtime::Interpreter,
    spec: &NativeCallSpec,
    _args: &[Value],
) -> Result<(Value, Vec<(usize, Value)>), RuntimeError> {
    Err(RuntimeError::new(format!(
        "NativeCall is not available in this build (cannot call '{}')",
        spec.symbol
    )))
}

#[cfg(test)]
mod library_name_tests {
    use super::*;

    /// `is native('foo', v1)` names one exact file — the whole point of
    /// spelling the ABI version is that the undecorated `libfoo.so` is often
    /// absent on a runtime-only system, so the version replaces the candidate
    /// list rather than extending it.
    #[test]
    fn a_version_selects_one_decorated_file_name() {
        let expected = if cfg!(target_os = "macos") {
            "libfoo.1.dylib"
        } else if cfg!(target_os = "windows") {
            "foo.dll"
        } else {
            "libfoo.so.1"
        };
        assert_eq!(versioned_library_file_name("foo", "1"), expected);
        // A `Version` literal's `.Str` has already dropped the `v`, but the
        // documented `('foo', 'v1')` string spelling has not; `v1+` is a valid
        // Version literal too.
        assert_eq!(versioned_library_file_name("foo", "v1"), expected);
        assert_eq!(versioned_library_file_name("foo", "v1+"), expected);
    }

    #[test]
    fn a_multi_part_version_is_kept_whole() {
        let expected = if cfg!(target_os = "macos") {
            "libfoo.1.2.3.dylib"
        } else if cfg!(target_os = "windows") {
            "foo.dll"
        } else {
            "libfoo.so.1.2.3"
        };
        assert_eq!(versioned_library_file_name("foo", "v1.2.3"), expected);
    }

    /// An already-decorated name or a path is what the user meant; there is no
    /// stem to hang a version off.
    #[test]
    fn a_decorated_name_is_left_alone() {
        assert!(is_decorated_library_name("./lib/libfoo.so.3"));
        assert!(is_decorated_library_name("libfoo.dylib"));
        assert!(is_decorated_library_name("foo.dll"));
        assert!(!is_decorated_library_name("foo"));
        assert_eq!(
            versioned_library_file_name("libfoo.so.3", "9"),
            "libfoo.so.3"
        );
        assert_eq!(versioned_library_file_name("foo", ""), "foo");
    }
}

#[cfg(all(test, feature = "libffi"))]
mod tests {
    use super::*;

    fn carray_spec(elem: CType) -> ParamSpec {
        ParamSpec::carray(Some(elem), false)
    }

    /// An undefined `CArray[T]` argument (a type object) must marshal as a
    /// genuine NULL — libpq branches on the NULL-ness of `paramFormats`.
    #[test]
    fn undefined_carray_argument_is_null() {
        let ty = Value::package(crate::symbol::Symbol::intern("Pointer"));
        let (_, owner) = marshal_carray_arg(&carray_spec(CType::I32), &ty).unwrap();
        match owner {
            ArgOwner::Ptr(p) => assert!(p.is_null(), "expected a NULL pointer"),
            other => panic!(
                "expected ArgOwner::Ptr, got {:?}",
                std::mem::discriminant(&other)
            ),
        }
    }

    /// An undefined element of a `CArray[Str]` (`$a[$i] = Str`) is a NULL
    /// `char*` — libpq's `PQconnectdbParams` key array is terminated this way.
    #[test]
    fn undefined_carray_str_element_is_null() {
        let arr = Value::array(vec![
            Value::str("host".to_string()),
            Value::package(crate::symbol::Symbol::intern("Str")),
        ]);
        let (_, owner) = marshal_carray_arg(&carray_spec(CType::Str), &arr).unwrap();
        match owner {
            ArgOwner::CArrayStr { ptrs, .. } => {
                assert_eq!(ptrs.len(), 3, "two elements + terminator");
                assert!(!ptrs[0].is_null(), "defined element is a real char*");
                assert!(ptrs[1].is_null(), "type-object element is NULL");
                assert!(ptrs[2].is_null(), "the array stays NULL-terminated");
            }
            _ => panic!("expected ArgOwner::CArrayStr"),
        }
    }
}
