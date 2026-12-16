//! A parameter's compiled signature-time expressions (ADR-0133), kept in the
//! erased [`HostCell`] its `ParamDef` carries (ADR-21905 D3).
//!
//! Every clone of a parse node shares one cell, so every copy of the node
//! (plans, the `stmt_pool` entry, a closure's shared signature,
//! `CompiledFunction::param_defs`) sees one fill. A cell the compiler never
//! filled makes the binder fall back to evaluating the AST.
//!
//! A cell read from a cached compile keeps its chunks encoded until the
//! binder first asks for them: a module declares far more parameters than a
//! program calls, and decoding every one at load was ~1M instructions of
//! `use Test` (#19821).

use crate::ast::host_slot::{HostAny, HostCell, HostCellCodec};
use std::sync::{Arc, OnceLock};

/// The bytecode for a parameter's signature-time expressions, compiled once in
/// the declaring scope by `Compiler::attach_param_chunks` (ADR-0133).
///
/// Each chunk is a standalone unit with no local slots: every variable it names
/// resolves through the env the binder has set up (earlier parameters, `$_`,
/// the routine's captures), exactly as the `eval_block_value` compile it
/// replaces resolved them.
#[derive(Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub(crate) struct ParamChunks {
    /// The `where` clause: the block's statements for `where { ... }`, the
    /// expression itself otherwise.
    pub(crate) where_chunk: Option<crate::opcode::CompiledDeclExpr>,
    /// True when `where_chunk` is the BODY of a one-argument WhateverCode
    /// (`where * < 100`) rather than the expression building it: the binder
    /// has already bound `$_` to the value under test, so the chunk's result
    /// is the predicate's answer, with no closure built or called per check.
    pub(crate) where_inline_predicate: bool,
    /// When the inline predicate is one comparison of `$_` against an
    /// integer literal (`where * < 100`), that comparison: the binder answers
    /// it without running `where_chunk` (`crate::predicate_shape`).
    pub(crate) where_int_compare: Option<crate::predicate_shape::TopicIntCompare>,
    /// A default expression that is not an immutable scalar literal.
    pub(crate) default_chunk: Option<crate::opcode::CompiledDeclExpr>,
    /// One entry per `shape_constraints` element; `None` for a `*` or literal
    /// dimension the binder reads without evaluating.
    pub(crate) shape_chunks: Vec<Option<crate::opcode::CompiledDeclExpr>>,
}

/// What a parameter's cell holds: the chunks, or the bytes they decode from.
#[derive(Default)]
struct ParamSlot {
    chunks: OnceLock<ParamChunks>,
    /// The chunks as the codec wrote them, with the symbol table of the
    /// compile they came from; decoded into `chunks` on the first read.
    encoded: Option<EncodedChunks>,
}

struct EncodedChunks {
    bytes: Box<[u8]>,
    symbols: Arc<[crate::symbol::Symbol]>,
}

impl ParamSlot {
    // Cost: O(1), or O(n) once to decode cached chunks, n = their size.
    #[inline]
    fn get(&self) -> Option<&ParamChunks> {
        match self.chunks.get() {
            Some(chunks) => Some(chunks),
            None => self.decode_encoded(),
        }
    }

    /// The cold half of [`Self::get`]: decode the cached chunks, if any. A
    /// slot whose bytes do not decode reads as empty, as it did when the
    /// load decoded it.
    #[cold]
    fn decode_encoded(&self) -> Option<&ParamChunks> {
        let encoded = self.encoded.as_ref()?;
        let chunks =
            crate::precomp_codec::decode_body::<ParamChunks>(&encoded.bytes, &encoded.symbols)
                .ok()?;
        Some(self.chunks.get_or_init(|| chunks))
    }
}

/// Typed access to a `ParamDef`'s [`HostCell`].
pub(crate) trait ParamCode {
    /// The parameter's chunks, if the compiler (or a cached compile) filled them.
    fn chunks(&self) -> Option<&ParamChunks>;

    /// Fill the cell; a cell already filled (the same parse node reached by a
    /// second compile of its routine, or a cached compile's chunks) keeps its
    /// first chunks.
    fn fill_chunks(&self, make: impl FnOnce() -> ParamChunks);

    /// Whether the cell holds chunks, decoded or still encoded.
    fn has_chunks(&self) -> bool;
}

impl ParamCode for HostCell {
    // Cost: O(1), or O(n) once to decode cached chunks, n = their size.
    #[inline]
    fn chunks(&self) -> Option<&ParamChunks> {
        self.get::<ParamSlot>()?.get()
    }

    // Cost: O(1) plus `make`.
    fn fill_chunks(&self, make: impl FnOnce() -> ParamChunks) {
        if let Some(slot) = self.get_or_init(ParamSlot::default)
            && slot.get().is_none()
        {
            slot.chunks.get_or_init(make);
        }
    }

    // Cost: O(1).
    #[inline]
    fn has_chunks(&self) -> bool {
        self.get::<ParamSlot>()
            .is_some_and(|slot| slot.chunks.get().is_some() || slot.encoded.is_some())
    }
}

/// A parameter's compiled chunks travel with compiled bytecode
/// (ADR-11756 §2.4), but not with the AST cache: a `ParamDef` inside a cached
/// compile carries them as bytes in the codec's own encoding, and anywhere else
/// it serializes as empty, the way a freshly parsed node starts.
static PARAM_CODEC: HostCellCodec = HostCellCodec {
    encode: encode_param_slot,
    decode: decode_param_slot,
};

fn encode_param_slot(value: &HostAny) -> Option<Vec<u8>> {
    let chunks = value.downcast_ref::<ParamSlot>()?.get()?;
    if !crate::precomp_codec::param_chunks_encoding_active() {
        return None;
    }
    crate::precomp_codec::encode_nested(chunks).ok()
}

fn decode_param_slot(bytes: Vec<u8>) -> Option<Arc<HostAny>> {
    // Outside a codec decode there is no symbol table to read the bytes
    // with, and the cell starts empty, as before.
    let symbols = crate::precomp_codec::current_decode_symbols()?;
    Some(Arc::new(ParamSlot {
        chunks: OnceLock::new(),
        encoded: Some(EncodedChunks {
            bytes: bytes.into_boxed_slice(),
            symbols,
        }),
    }))
}

/// Make parameter cells encode through the precompilation codec. Called by
/// the codec's entry points before they serialize or deserialize a tree.
// Cost: O(1).
#[inline]
pub(crate) fn install_codec() {
    crate::ast::host_slot::install_host_cell_codec(&PARAM_CODEC);
}
