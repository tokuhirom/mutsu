//! The codec of `CompiledFunction`: every field, in declaration order (see the parent module).

use super::{decode_serde, decode_set, encode_sym_set};
use crate::opcode::CompiledFunction;
use crate::precomp_codec::DecodeCtx;
use bincode::de::Decoder;
use bincode::enc::Encoder;
use bincode::error::{DecodeError, EncodeError};
use bincode::serde::Compat;
use bincode::{Decode, Encode};

impl Encode for CompiledFunction {
    // Cost: O(n), n = size of the chunk.
    fn encode<E: Encoder>(&self, encoder: &mut E) -> Result<(), EncodeError> {
        let CompiledFunction {
            code,
            source_file,
            params,
            param_defs,
            return_type,
            return_spec_capture_free,
            return_spec_is_import,
            return_spec_cache: _,
            frame_needs_memo: _,
            positional_prologue_memo: _,
            fingerprint,
            is_hidden_from_backtrace,
            empty_sig,
            is_rw,
            is_cached,
            is_raw,
            uses_return_rw,
            keeps_returned_proxy,
            has_rw_positional_param,
            has_raw_positional_param,
            has_copy_positional_param,
            aggregate_positional_params,
            param_local_slots,
            params_fill_frame,
            has_inner_subs,
            inner_subs_are_closures,
            declares_inner_routines,
            captured_fatal_mode,
            named_call_plan,
            deprecated_info,
            trir,
            multi_trir,
            declared_locals,
            param_name_syms,
            param_fast_types,
            param_itemize_on_bind,
            param_const_fills,
            light_required_positionals,
            light_full_arity_only,
            return_fast_type,
            return_smiley,
            return_definite_const,
            block_phasers,
            package,
            compiled_fns,
            memo_cache: _,
            package_sym_cache: _,
            source_file_sym_cache: _,
            package_routine_scoped_cache: _,
            outer_var_reads_cache: _,
            names_self_or_closes_cache: _,
        } = self;
        code.encode(encoder)?;
        source_file.encode(encoder)?;
        params.encode(encoder)?;
        Compat(param_defs).encode(encoder)?;
        return_type.encode(encoder)?;
        return_spec_capture_free.encode(encoder)?;
        return_spec_is_import.encode(encoder)?;
        fingerprint.encode(encoder)?;
        is_hidden_from_backtrace.encode(encoder)?;
        empty_sig.encode(encoder)?;
        is_rw.encode(encoder)?;
        is_cached.encode(encoder)?;
        is_raw.encode(encoder)?;
        uses_return_rw.encode(encoder)?;
        keeps_returned_proxy.encode(encoder)?;
        has_rw_positional_param.encode(encoder)?;
        has_raw_positional_param.encode(encoder)?;
        has_copy_positional_param.encode(encoder)?;
        aggregate_positional_params.encode(encoder)?;
        param_local_slots.encode(encoder)?;
        params_fill_frame.encode(encoder)?;
        has_inner_subs.encode(encoder)?;
        inner_subs_are_closures.encode(encoder)?;
        declares_inner_routines.encode(encoder)?;
        captured_fatal_mode.encode(encoder)?;
        named_call_plan.encode(encoder)?;
        deprecated_info.encode(encoder)?;
        trir.encode(encoder)?;
        multi_trir.encode(encoder)?;
        match declared_locals {
            None => false.encode(encoder)?,
            Some(set) => {
                true.encode(encoder)?;
                encode_sym_set(set, encoder)?;
            }
        }
        param_name_syms.encode(encoder)?;
        param_fast_types.encode(encoder)?;
        param_itemize_on_bind.encode(encoder)?;
        param_const_fills.encode(encoder)?;
        light_required_positionals.encode(encoder)?;
        light_full_arity_only.encode(encoder)?;
        return_fast_type.encode(encoder)?;
        return_smiley.encode(encoder)?;
        return_definite_const.encode(encoder)?;
        Compat(block_phasers).encode(encoder)?;
        package.encode(encoder)?;
        compiled_fns.encode(encoder)?;
        Ok(())
    }
}

impl Decode<DecodeCtx> for CompiledFunction {
    // Cost: O(n), n = size of the chunk.
    fn decode<D: Decoder<Context = DecodeCtx>>(decoder: &mut D) -> Result<Self, DecodeError> {
        Ok(CompiledFunction {
            code: Decode::decode(decoder)?,
            source_file: Decode::decode(decoder)?,
            params: Decode::decode(decoder)?,
            param_defs: decode_serde(decoder)?,
            return_type: Decode::decode(decoder)?,
            return_spec_capture_free: Decode::decode(decoder)?,
            return_spec_is_import: Decode::decode(decoder)?,
            return_spec_cache: Default::default(),
            frame_needs_memo: Default::default(),
            positional_prologue_memo: Default::default(),
            fingerprint: Decode::decode(decoder)?,
            is_hidden_from_backtrace: Decode::decode(decoder)?,
            empty_sig: Decode::decode(decoder)?,
            is_rw: Decode::decode(decoder)?,
            is_cached: Decode::decode(decoder)?,
            is_raw: Decode::decode(decoder)?,
            uses_return_rw: Decode::decode(decoder)?,
            keeps_returned_proxy: Decode::decode(decoder)?,
            has_rw_positional_param: Decode::decode(decoder)?,
            has_raw_positional_param: Decode::decode(decoder)?,
            has_copy_positional_param: Decode::decode(decoder)?,
            aggregate_positional_params: Decode::decode(decoder)?,
            param_local_slots: Decode::decode(decoder)?,
            params_fill_frame: Decode::decode(decoder)?,
            has_inner_subs: Decode::decode(decoder)?,
            inner_subs_are_closures: Decode::decode(decoder)?,
            declares_inner_routines: Decode::decode(decoder)?,
            captured_fatal_mode: Decode::decode(decoder)?,
            named_call_plan: Decode::decode(decoder)?,
            deprecated_info: Decode::decode(decoder)?,
            trir: Decode::decode(decoder)?,
            multi_trir: Decode::decode(decoder)?,
            declared_locals: if bool::decode(decoder)? {
                Some(decode_set(decoder)?)
            } else {
                None
            },
            param_name_syms: Decode::decode(decoder)?,
            param_fast_types: Decode::decode(decoder)?,
            param_itemize_on_bind: Decode::decode(decoder)?,
            param_const_fills: Decode::decode(decoder)?,
            light_required_positionals: Decode::decode(decoder)?,
            light_full_arity_only: Decode::decode(decoder)?,
            return_fast_type: Decode::decode(decoder)?,
            return_smiley: Decode::decode(decoder)?,
            return_definite_const: Decode::decode(decoder)?,
            block_phasers: decode_serde(decoder)?,
            package: Decode::decode(decoder)?,
            compiled_fns: Decode::decode(decoder)?,
            memo_cache: Default::default(),
            package_sym_cache: Default::default(),
            source_file_sym_cache: Default::default(),
            package_routine_scoped_cache: Default::default(),
            outer_var_reads_cache: Default::default(),
            names_self_or_closes_cache: Default::default(),
        })
    }
}
bincode::impl_borrow_decode_with_context!(CompiledFunction, DecodeCtx);
