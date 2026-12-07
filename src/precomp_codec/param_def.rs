//! Native encoding for the common fields of a compiled parameter definition.
//! Expression and value payloads keep their existing serde representation.

use super::DecodeCtx;
use crate::ast::ParamDef;
use bincode::de::Decoder;
use bincode::enc::Encoder;
use bincode::error::{DecodeError, EncodeError};
use bincode::serde::Compat;
use bincode::{Decode, Encode};

fn decode_serde<T: serde::de::DeserializeOwned, D: Decoder<Context = DecodeCtx>>(
    decoder: &mut D,
) -> Result<T, DecodeError> {
    let Compat(value) = Compat::<T>::decode(decoder)?;
    Ok(value)
}

impl Encode for ParamDef {
    fn encode<E: Encoder>(&self, encoder: &mut E) -> Result<(), EncodeError> {
        self.name.encode(encoder)?;
        Compat(&self.target).encode(encoder)?;
        Compat(&self.default).encode(encoder)?;
        self.multi_invocant.encode(encoder)?;
        self.required.encode(encoder)?;
        self.named.encode(encoder)?;
        self.named_alias.encode(encoder)?;
        self.slurpy.encode(encoder)?;
        self.double_slurpy.encode(encoder)?;
        self.onearg.encode(encoder)?;
        self.sigilless.encode(encoder)?;
        self.type_constraint.encode(encoder)?;
        self.type_capture.encode(encoder)?;
        self.type_capture_smiley.encode(encoder)?;
        Compat(&self.literal_value).encode(encoder)?;
        Compat(&self.sub_signature).encode(encoder)?;
        Compat(&self.where_constraint).encode(encoder)?;
        self.traits.encode(encoder)?;
        Compat(&self.trait_args).encode(encoder)?;
        self.optional_marker.encode(encoder)?;
        Compat(&self.outer_sub_signature).encode(encoder)?;
        Compat(&self.code_signature).encode(encoder)?;
        self.is_invocant.encode(encoder)?;
        self.implicit_invocant.encode(encoder)?;
        self.does_target.encode(encoder)?;
        Compat(&self.shape_constraints).encode(encoder)?;
        self.block_param.encode(encoder)?;
        Compat(&self.code).encode(encoder)?;
        Compat(&self.spans).encode(encoder)
    }
}

impl Decode<DecodeCtx> for ParamDef {
    fn decode<D: Decoder<Context = DecodeCtx>>(decoder: &mut D) -> Result<Self, DecodeError> {
        Ok(Self {
            name: Decode::decode(decoder)?,
            target: decode_serde(decoder)?,
            default: decode_serde(decoder)?,
            multi_invocant: Decode::decode(decoder)?,
            required: Decode::decode(decoder)?,
            named: Decode::decode(decoder)?,
            named_alias: Decode::decode(decoder)?,
            slurpy: Decode::decode(decoder)?,
            double_slurpy: Decode::decode(decoder)?,
            onearg: Decode::decode(decoder)?,
            sigilless: Decode::decode(decoder)?,
            type_constraint: Decode::decode(decoder)?,
            type_capture: Decode::decode(decoder)?,
            type_capture_smiley: Decode::decode(decoder)?,
            literal_value: decode_serde(decoder)?,
            sub_signature: decode_serde(decoder)?,
            where_constraint: decode_serde(decoder)?,
            traits: Decode::decode(decoder)?,
            trait_meta: Default::default(),
            trait_args: decode_serde(decoder)?,
            optional_marker: Decode::decode(decoder)?,
            outer_sub_signature: decode_serde(decoder)?,
            code_signature: decode_serde(decoder)?,
            is_invocant: Decode::decode(decoder)?,
            implicit_invocant: Decode::decode(decoder)?,
            does_target: Decode::decode(decoder)?,
            shape_constraints: decode_serde(decoder)?,
            block_param: Decode::decode(decoder)?,
            code: decode_serde(decoder)?,
            spans: decode_serde(decoder)?,
        })
    }
}

bincode::impl_borrow_decode_with_context!(ParamDef, DecodeCtx);
