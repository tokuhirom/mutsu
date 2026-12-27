//! The codec of `TrChunk`: every field, in declaration order. Its `id` keys a
//! per-process cache, so decoding mints a fresh one, as compiling does; the
//! run-time `def_file` stamp and `loop_heat` budget start afresh.

use crate::precomp_codec::DecodeCtx;
use crate::trir_ir::loop_heat::LoopHeat;
use crate::trir_ir::{TrChunk, TrOp};
use bincode::de::Decoder;
use bincode::enc::Encoder;
use bincode::error::{DecodeError, EncodeError};
use bincode::{Decode, Encode};

impl Encode for TrChunk {
    // Cost: O(n), n = size of the chunk.
    fn encode<E: Encoder>(&self, encoder: &mut E) -> Result<(), EncodeError> {
        let TrChunk {
            id: _,
            ops,
            constants,
            n_native,
            n_obj,
            params,
            outers,
            name,
            calls,
            methods,
            def_file: _,
            is_hidden_from_backtrace,
            return_check,
            inline_regions,
            readonly_slots,
            copy_masks,
            lexical_routines,
            closures,
            method_sites: _,
            return_cache: _,
            loop_heat: _,
        } = self;
        ops.encode(encoder)?;
        constants.encode(encoder)?;
        n_native.encode(encoder)?;
        n_obj.encode(encoder)?;
        params.encode(encoder)?;
        outers.encode(encoder)?;
        name.encode(encoder)?;
        calls.encode(encoder)?;
        methods.encode(encoder)?;
        is_hidden_from_backtrace.encode(encoder)?;
        return_check.encode(encoder)?;
        inline_regions.encode(encoder)?;
        readonly_slots.encode(encoder)?;
        copy_masks.encode(encoder)?;
        lexical_routines
            .get()
            .map_or(&[][..], Vec::as_slice)
            .encode(encoder)?;
        closures.encode(encoder)?;
        Ok(())
    }
}

impl Decode<DecodeCtx> for TrChunk {
    // Cost: O(n), n = size of the chunk.
    fn decode<D: Decoder<Context = DecodeCtx>>(decoder: &mut D) -> Result<Self, DecodeError> {
        let ops: Vec<TrOp> = Decode::decode(decoder)?;
        let counted = ops.iter().any(|op| matches!(op, TrOp::JumpBackCounted(_)));
        Ok(TrChunk {
            loop_heat: LoopHeat::new(counted),
            // A fresh identity: the per-chunk free-variable cache keys on it.
            id: crate::trir_ir::next_chunk_id(),
            ops,
            constants: Decode::decode(decoder)?,
            n_native: Decode::decode(decoder)?,
            n_obj: Decode::decode(decoder)?,
            params: Decode::decode(decoder)?,
            outers: Decode::decode(decoder)?,
            name: Decode::decode(decoder)?,
            calls: Decode::decode(decoder)?,
            methods: Decode::decode(decoder)?,
            def_file: Default::default(),
            is_hidden_from_backtrace: Decode::decode(decoder)?,
            return_check: Decode::decode(decoder)?,
            inline_regions: Decode::decode(decoder)?,
            readonly_slots: Decode::decode(decoder)?,
            copy_masks: Decode::decode(decoder)?,
            lexical_routines: {
                let refs: Vec<crate::opcode::FrameLexicalRef> = Decode::decode(decoder)?;
                let cell = std::sync::OnceLock::new();
                if !refs.is_empty() {
                    let _ = cell.set(refs);
                }
                cell
            },
            closures: Decode::decode(decoder)?,
            method_sites: Default::default(),
            return_cache: Default::default(),
        })
    }
}
bincode::impl_borrow_decode_with_context!(TrChunk, DecodeCtx);
