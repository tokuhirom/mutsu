//! The encoding of compiled bytecode for the precompilation cache
//! (ADR-11756 §2.4).
//!
//! Plain data is encoded by bincode 2's derive. The boundaries where the
//! policy lives are written here by hand:
//!
//! - **`Symbol`** is an index into a per-entry string table. Encoding collects
//!   the table in a thread-local scoped to one [`encode`] call (bincode's
//!   `Encode` has no context argument). Decoding hands the table to the decoder
//!   as its context ([`DecodeCtx`]); an entry is interned the first time it is
//!   read, so a name used a thousand times is interned once per load, and a
//!   name only an unread routine body uses is not interned at all.
//! - **`Value`** is encoded through [`PortableValue`], which refuses a value that
//!   carries an object identity (ADR-11756 §2.3). A refusal makes the whole
//!   entry uncacheable, and the module keeps today's compile-on-load path.
//! - **Runtime caches** inside `CompiledCode` / `CompiledFunction` are not
//!   encoded; those types have hand-written codecs that rebuild them empty.
//!
//! The format is private to one build: the precompilation cache already
//! discards every entry when the binary changes, so nothing here is versioned
//! beyond that.

pub mod cache_version;
mod compiled;
mod sites;

use crate::symbol::Symbol;
use crate::value::{PortableValue, Value};
use bincode::de::{BorrowDecoder, Decoder};
use bincode::enc::Encoder;
use bincode::error::{DecodeError, EncodeError};
use bincode::{BorrowDecode, Decode, Encode};

pub use compiled::diff::first_difference;
pub use compiled::{decode_compiled, encode_compiled};

/// What the decoder carries: the entry's symbol table, shared with every nested decode of the same entry.
pub struct DecodeCtx {
    symbols: std::sync::Arc<SymbolTable>,
}

/// Whether an [`encode`] call is running on this thread.
// Cost: O(1).
pub fn encoding_active() -> bool {
    ENCODE_TABLE.with(|t| t.borrow().is_some())
}

thread_local! {
    static OMIT_PARAM_CHUNKS: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Run `f` with parameters' compiled chunks left out of every encoding
/// (`ParamCode` serializes as empty). For `MUTSU_PRECOMP_VERIFY`'s
/// comparison only: the chunks are derived from the parameter expressions,
/// which the comparison still covers, and a slot shared with a routine that
/// BEGIN-time code ran (a slang host deparsing through the injected
/// `RakuAST::Deparse`) is filled in the cached compile but not in a fresh
/// one (#22186).
// Cost: O(1) plus `f`.
pub fn without_param_chunks<R>(f: impl FnOnce() -> R) -> R {
    let saved = OMIT_PARAM_CHUNKS.with(|c| c.replace(true));
    let result = f();
    OMIT_PARAM_CHUNKS.with(|c| c.set(saved));
    result
}

/// Whether a `ParamCode` should encode its chunks: an [`encode`] call is
/// running and [`without_param_chunks`] is not in effect on this thread.
// Cost: O(1).
pub fn param_chunks_encoding_active() -> bool {
    encoding_active() && !OMIT_PARAM_CHUNKS.with(std::cell::Cell::get)
}

/// Encode `value` inside a running [`encode`] call, sharing its symbol table:
/// for compiled data that sits inside a serde-encoded AST node (a parameter's
/// precompiled chunks).
// Cost: O(n), n = size of the value.
pub fn encode_nested<T: Encode>(value: &T) -> Result<Vec<u8>, EncodeError> {
    bincode::encode_to_vec(value, config())
}

/// The symbol table of the [`decode`] call running on this thread, for a
/// value that keeps [`encode_nested`] bytes to decode later with
/// [`decode_body`]. `None` outside one.
// Cost: O(1).
pub fn current_decode_symbols() -> Option<std::sync::Arc<SymbolTable>> {
    DECODE_SYMBOLS.with(|s| s.borrow().clone())
}

/// bincode configuration shared by both directions.
fn config() -> impl bincode::config::Config {
    bincode::config::standard()
}

/// Encode `value` as `[symbol table][payload]`.
///
/// Fails if anything inside refuses to be cached (an identity-carrying
/// constant), in which case the caller stores no compiled section.
// Cost: O(n), n = size of the encoded value.
pub fn encode<T: Encode>(value: &T) -> Result<Vec<u8>, EncodeError> {
    crate::param_code::install_codec();
    crate::value::install_host_value_codec();
    struct Reset;
    impl Drop for Reset {
        fn drop(&mut self) {
            ENCODE_TABLE.with(|t| *t.borrow_mut() = None);
        }
    }
    let reentered = ENCODE_TABLE.with(|t| {
        let mut t = t.borrow_mut();
        let reentered = t.is_some();
        *t = Some(EncodeTable::default());
        reentered
    });
    if reentered {
        return Err(EncodeError::Other("precomp_codec::encode is not reentrant"));
    }
    let _reset = Reset;
    let payload = bincode::encode_to_vec(value, config())?;
    let strings =
        ENCODE_TABLE.with(|t| t.borrow_mut().take().map(|t| t.strings).unwrap_or_default());
    let mut text = String::new();
    let mut ends = Vec::with_capacity(strings.len());
    for name in &strings {
        text.push_str(name);
        ends.push(u32::try_from(text.len()).map_err(|_| EncodeError::Other("too many names"))?);
    }
    let mut out = bincode::encode_to_vec((&text, &ends), config())?;
    out.extend_from_slice(&payload);
    Ok(out)
}

/// Decode a value written by [`encode`].
// Cost: O(n + s), n = size of the payload, s = symbols in the table; those the
// payload names are interned.
pub fn decode<T: Decode<DecodeCtx>>(bytes: &[u8]) -> Result<T, DecodeError> {
    crate::param_code::install_codec();
    crate::value::install_host_value_codec();
    let ((text, ends), used): ((String, Vec<u32>), usize) =
        bincode::decode_from_slice(bytes, config())?;
    let symbols = std::sync::Arc::new(SymbolTable::new(text, ends));
    struct Restore(Option<std::sync::Arc<SymbolTable>>);
    impl Drop for Restore {
        fn drop(&mut self) {
            let outer = self.0.take();
            DECODE_SYMBOLS.with(|s| *s.borrow_mut() = outer);
        }
    }
    let outer = DECODE_SYMBOLS.with(|s| s.borrow_mut().replace(symbols.clone()));
    let _restore = Restore(outer);
    let ctx = DecodeCtx { symbols };
    let (value, _) = bincode::decode_from_slice_with_context(&bytes[used..], config(), ctx)?;
    Ok(value)
}

/// Decode a body written by [`encode_nested`], after the entry it belongs to was
/// decoded: `symbols` is that entry's table. Serde-decoded symbols inside the body
/// read the thread-local table, so it is installed around the call.
// Cost: O(n), n = size of the body.
pub fn decode_body<T: Decode<DecodeCtx>>(
    bytes: &[u8],
    symbols: &std::sync::Arc<SymbolTable>,
) -> Result<T, DecodeError> {
    crate::param_code::install_codec();
    crate::value::install_host_value_codec();
    struct Restore(Option<std::sync::Arc<SymbolTable>>);
    impl Drop for Restore {
        fn drop(&mut self) {
            let outer = self.0.take();
            DECODE_SYMBOLS.with(|s| *s.borrow_mut() = outer);
        }
    }
    let outer = DECODE_SYMBOLS.with(|s| s.borrow_mut().replace(symbols.clone()));
    let _restore = Restore(outer);
    let ctx = DecodeCtx {
        symbols: symbols.clone(),
    };
    let (value, _) = bincode::decode_from_slice_with_context(bytes, config(), ctx)?;
    Ok(value)
}

use crate::symbol_serde::{DECODE_SYMBOLS, ENCODE_TABLE, EncodeTable, SymbolTable};

impl Decode<DecodeCtx> for Symbol {
    // Cost: O(1), plus one intern per name of the entry.
    fn decode<D: Decoder<Context = DecodeCtx>>(decoder: &mut D) -> Result<Self, DecodeError> {
        let idx = u32::decode(decoder)? as usize;
        decoder
            .context()
            .symbols
            .get(idx)
            .ok_or(DecodeError::Other("symbol index out of range"))
    }
}
bincode::impl_borrow_decode_with_context!(Symbol, DecodeCtx);

impl Encode for Value {
    // Cost: O(n), n = size of the value.
    fn encode<E: Encoder>(&self, encoder: &mut E) -> Result<(), EncodeError> {
        let portable = PortableValue::from_value(self).map_err(EncodeError::OtherString)?;
        bincode::serde::Compat(portable).encode(encoder)
    }
}

impl<C> Decode<C> for Value {
    // Cost: O(n), n = size of the value.
    fn decode<D: Decoder<Context = C>>(decoder: &mut D) -> Result<Self, DecodeError> {
        let bincode::serde::Compat(portable): bincode::serde::Compat<PortableValue> =
            Decode::decode(decoder)?;
        Ok(portable.into_value())
    }
}

impl<'de, C> BorrowDecode<'de, C> for Value {
    fn borrow_decode<D: BorrowDecoder<'de, Context = C>>(
        decoder: &mut D,
    ) -> Result<Self, DecodeError> {
        Decode::decode(decoder)
    }
}

/// `MUTSU_PRECOMP_ROUNDTRIP=1`: every compile's result is encoded, decoded and
/// re-encoded, the two encodings must match byte for byte, and the decoded copy
/// is what runs. Running a suite this way checks that the codec loses nothing
/// the program can observe, before any entry is written to disk (ADR-11756 §5,
/// step 2). A compile the codec refuses (an identity-carrying constant) runs as
/// compiled.
// Cost: O(1) after the first call.
pub fn roundtrip_enabled() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| std::env::var("MUTSU_PRECOMP_ROUNDTRIP").is_ok_and(|v| v != "0"))
}

/// See [`roundtrip_enabled`]. `Err` describes how the codec failed its own
/// round trip; a chunk it refuses to encode is returned unchanged.
// Cost: O(n), n = size of the compiled code.
pub fn roundtrip(
    code: crate::opcode::CompiledCode,
    fns: crate::opcode::CompiledFns,
) -> Result<(crate::opcode::CompiledCode, crate::opcode::CompiledFns), String> {
    let Ok(first) = encode_compiled(&code, &fns) else {
        return Ok((code, fns));
    };
    let decoded = decode_compiled(&first)
        .map_err(|e| format!("precomp codec: cannot decode its own encoding: {e}"))?;
    let second = encode_compiled(&decoded.0, &decoded.1)
        .map_err(|e| format!("precomp codec: cannot re-encode a decoded chunk: {e}"))?;
    if first != second {
        return Err(format!(
            "precomp codec: a round trip changed the encoding: {}",
            describe_difference(&first, &second)
        ));
    }
    Ok(decoded)
}

/// Where two encodings first differ, with the bytes around it, for a
/// diagnostic.
// Cost: O(n), n = encoding length.
pub fn describe_difference(a: &[u8], b: &[u8]) -> String {
    let at = a
        .iter()
        .zip(b)
        .position(|(x, y)| x != y)
        .unwrap_or(a.len().min(b.len()));
    let lo = at.saturating_sub(64);
    format!(
        "{} vs {} bytes, first difference at {at}:\n{:?}\n{:?}",
        a.len(),
        b.len(),
        String::from_utf8_lossy(&a[lo..(at + 64).min(a.len())]),
        String::from_utf8_lossy(&b[lo..(at + 64).min(b.len())]),
    )
}
