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

/// How the value of a parameter's default expression may be computed once the
/// frame of the call is finished.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum DefaultRun {
    /// In a scope that shows the parameter itself as undefined.
    #[default]
    Scoped,
    /// Without one: the expression opens no scope and does not name its own
    /// parameter.
    Simple,
    /// On the frame's own stack: a [`Self::Simple`] expression that only
    /// combines constants and variables with built-in operators
    /// (`CompiledDeclExpr::is_operator_expression`).
    Operator,
    /// By reading the invocant's attribute: the expression is `$!x`
    /// (`CompiledDeclExpr::is_attribute_read`).
    Attribute,
    /// By reading the attribute that a generated accessor of the invocant
    /// answers: the expression is `$.x` or `self.x` ([`accessor_call`]).
    /// Another method of that name is called on the frame's own stack.
    Accessor,
    /// On the frame's own stack, for the container the call gives: `$.x` or
    /// `self.x` as the default of an `is rw` or `is raw` parameter.
    AccessorRef,
}

impl DefaultRun {
    /// How `chunk`, the default of `pd`, may run.
    // Cost: O(n + t), n = the chunk's ops and free variables, t = traits.
    pub fn of(chunk: &crate::opcode::CompiledDeclExpr, pd: &crate::ast::ParamDef) -> Self {
        if accessor_call(&chunk.code).is_some() {
            return Self::Accessor;
        }
        if is_accessor_ref_call(&chunk.code) {
            return Self::AccessorRef;
        }
        // An `is rw` or `is raw` parameter keeps the container a default gives.
        if pd.traits.iter().any(|t| t == "raw" || t == "rw") {
            Self::Scoped
        } else if chunk.is_attribute_read() {
            Self::Attribute
        } else if !chunk.opens_no_scope() || may_read_binding_of(&chunk.code, pd) {
            Self::Scoped
        } else if chunk.is_operator_expression() {
            Self::Operator
        } else {
            Self::Simple
        }
    }
}

/// The `is copy` scalars among `earlier`, the parameters before a default,
/// that a closure in the default's `chunk` captures
/// ([`ParamChunks::default_shares`]).
// Cost: O(c * f * p), c = closures of the chunk, f = free variables of one,
// p = `earlier`; O(1) without a closure.
pub fn default_shares(
    chunk: &crate::opcode::CompiledDeclExpr,
    earlier: &[crate::ast::ParamDef],
) -> Vec<crate::symbol::Symbol> {
    let mut shares = Vec::new();
    for closure in &chunk.code.closure_compiled_codes {
        for &sym in &closure.free_var_syms {
            let shared = earlier.iter().any(|pd| {
                !pd.sigilless
                    && !pd.name.starts_with(['@', '%', '&'])
                    && pd.traits.iter().any(|t| t == "copy")
                    && sym.with_str(|name| name == pd.name)
            });
            if shared && !shares.contains(&sym) {
                shares.push(sym);
            }
        }
    }
    shares
}

/// The method that `code` calls when it is one call without arguments on the
/// invocant (`$.x`, `self.x`), and whether the value is itemized (`$.x`).
// Cost: O(1).
pub fn accessor_call(code: &crate::opcode::CompiledCode) -> Option<(crate::symbol::Symbol, bool)> {
    use crate::opcode::OpCode;
    let ops = match code.ops.as_slice() {
        [ops @ .., OpCode::SetTopic] => ops,
        ops => ops,
    };
    let (ops, itemized) = match ops {
        [ops @ .., OpCode::Itemize] => (ops, true),
        [ops @ .., OpCode::DerefResult] => (ops, false),
        ops => (ops, false),
    };
    let [receiver, call] = ops else {
        return None;
    };
    self_call(code, receiver, call).map(|method| (method, itemized))
}

/// Whether `code` is one call without arguments on the invocant that gives the
/// container the method answers with ([`DefaultRun::AccessorRef`]).
// Cost: O(1).
fn is_accessor_ref_call(code: &crate::opcode::CompiledCode) -> bool {
    use crate::opcode::OpCode;
    let ops = match code.ops.as_slice() {
        [ops @ .., OpCode::SetTopic] => ops,
        ops => ops,
    };
    matches!(ops, [receiver, OpCode::MarkAccessorRefContext, call]
        if self_call(code, receiver, call).is_some())
}

/// The method of `call` when it is made without arguments on `receiver`, the
/// invocant.
// Cost: O(1).
fn self_call(
    code: &crate::opcode::CompiledCode,
    receiver: &crate::opcode::OpCode,
    call: &crate::opcode::OpCode,
) -> Option<crate::symbol::Symbol> {
    use crate::opcode::OpCode;
    match receiver {
        OpCode::GetSelfOrNoSelf(_) => {}
        OpCode::GetGlobal(name, _)
        | OpCode::GetBareWord(name, _)
        | OpCode::GetBareWordOverScalar(name, _)
            if code.const_sym(*name).with_str(|name| name == "self") => {}
        _ => return None,
    }
    match call {
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            ..
        }
        | OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            ..
        } => Some(code.const_sym(*name_idx)),
        _ => None,
    }
}

/// Whether `code` may read a variable that `pd` binds: its own, or one that
/// its sub-signature names (`:tol(:$tolerance)` binds `$tolerance`).
// Cost: O(p * f), p = parameters in the tree of `pd`, f = free variables.
fn may_read_binding_of(code: &crate::opcode::CompiledCode, pd: &crate::ast::ParamDef) -> bool {
    may_read_parameter(code, pd)
        || [&pd.sub_signature, &pd.outer_sub_signature]
            .into_iter()
            .flatten()
            .flatten()
            .any(|leaf| may_read_binding_of(code, leaf))
}

/// Whether `code` may read the parameter `pd`. A term (`\x`) and a routine
/// call (`c()` of a `&c`) are not among its free variables, so a parameter
/// they could name counts as read.
// Cost: O(f), f = free variables of `code`.
pub(crate) fn may_read_parameter(
    code: &crate::opcode::CompiledCode,
    pd: &crate::ast::ParamDef,
) -> bool {
    let name = pd.name.as_str();
    if pd.sigilless || name.starts_with('&') {
        return true;
    }
    let bare = name.trim_start_matches('$');
    code.free_var_syms
        .iter()
        .any(|sym| sym.with_str(|free| free == name || free == bare))
}

/// Whether `chunk`, the `where` clause of `pd`, may read `pd` by its name, so
/// that a binder asking the clause before it binds has to show the value under
/// that name. A parameter that is more than a plain variable (`$*x`, `$!x`, a
/// destructured one) counts as read, and so does any for a clause with a body
/// of its own, whose free variables do not say everything it names.
// Cost: O(f), f = free variables of the chunk.
pub fn where_may_read_param(
    chunk: &crate::opcode::CompiledDeclExpr,
    pd: &crate::ast::ParamDef,
) -> bool {
    let plain = pd
        .name
        .trim_start_matches(['$', '@', '%'])
        .starts_with(|c: char| c.is_alphabetic() || c == '_');
    !plain
        || pd.sub_signature.is_some()
        || pd.outer_sub_signature.is_some()
        || chunk.code.needs_reflective_capture
        || !chunk.code.stmt_pool.is_empty()
        || may_read_parameter(&chunk.code, pd)
}

/// The bytecode for a parameter's signature-time expressions, compiled once in
/// the declaring scope by `Compiler::attach_param_chunks` (ADR-0133).
///
/// Each chunk is a standalone unit with no local slots: every variable it names
/// resolves through the env the binder has set up (earlier parameters, `$_`,
/// the routine's captures), exactly as the `eval_block_value` compile it
/// replaces resolved them.
#[derive(Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct ParamChunks {
    /// The `where` clause: the block's statements for `where { ... }`, the
    /// expression itself otherwise.
    pub where_chunk: Option<crate::opcode::CompiledDeclExpr>,
    /// True when `where_chunk` is the BODY of a one-argument WhateverCode
    /// (`where * < 100`) rather than the expression building it: the binder
    /// has already bound `$_` to the value under test, so the chunk's result
    /// is the predicate's answer, with no closure built or called per check.
    pub where_inline_predicate: bool,
    /// When the inline predicate is one comparison of `$_` against an
    /// integer literal (`where * < 100`), that comparison: the binder answers
    /// it without running `where_chunk` (`crate::predicate_shape`).
    pub where_int_compare: Option<crate::predicate_shape::TopicIntCompare>,
    /// The placeholders of a `where { $^n > 0 }` block, without their sigils:
    /// all stand for the value under test.
    pub where_placeholders: Vec<String>,
    /// Whether `where_chunk` may read the parameter by its name
    /// ([`where_may_read_param`]).
    pub where_may_read_param: bool,
    /// A default expression that is not an immutable scalar literal.
    pub default_chunk: Option<crate::opcode::CompiledDeclExpr>,
    /// How `default_chunk` may run.
    pub default_run: DefaultRun,
    /// The `is copy` scalars of the signature that a closure in
    /// `default_chunk` captures. The body and the closure may both assign
    /// one, so the binder puts it in a shared cell before the default runs.
    pub default_shares: Vec<crate::symbol::Symbol>,
    /// The scalar value of a default that is the name of a constant: what the
    /// signature shows for it.
    pub default_constant: Option<crate::value::Value>,
    /// One entry per `shape_constraints` element; `None` for a `*` or literal
    /// dimension the binder reads without evaluating.
    pub shape_chunks: Vec<Option<crate::opcode::CompiledDeclExpr>>,
}

/// What a parameter's cell holds: the chunks, or the bytes they decode from,
/// and the type its constraint names.
#[derive(Default)]
struct ParamSlot {
    /// The registered name of the type the constraint names where the
    /// signature is written (see [`ParamCode::written_type`]).
    written_type: OnceLock<Box<str>>,
    chunks: OnceLock<ParamChunks>,
    /// The chunks as the codec wrote them, with the symbol table of the
    /// compile they came from; decoded into `chunks` on the first read.
    encoded: Option<EncodedChunks>,
}

struct EncodedChunks {
    bytes: Box<[u8]>,
    symbols: Arc<crate::symbol_serde::SymbolTable>,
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
pub trait ParamCode {
    /// The parameter's chunks, if the compiler (or a cached compile) filled them.
    fn chunks(&self) -> Option<&ParamChunks>;

    /// Fill the cell; a cell already filled (the same parse node reached by a
    /// second compile of its routine, or a cached compile's chunks) keeps its
    /// first chunks.
    fn fill_chunks(&self, make: impl FnOnce() -> ParamChunks);

    /// Whether the cell holds chunks, decoded or still encoded.
    fn has_chunks(&self) -> bool;

    /// The registered name of the class or role the parameter's constraint
    /// names in the scope the signature is written in (`C`, or `C\0<id>` for
    /// a `my class C`), when the compiler saw its declaration. A caller's
    /// lexical type of the same spelling is another type (#23111).
    fn written_type(&self) -> Option<&str>;

    /// Whether the constraint names a `my` type of the scope the signature is
    /// written in, which an import of the same name does not replace.
    // Cost: O(n), n = length of the registered name.
    fn names_lexical_type(&self) -> bool {
        self.written_type().is_some_and(is_lexical_type_key)
    }

    /// Record [`Self::written_type`]; the first record wins.
    fn set_written_type(&self, registered: &str);
}

/// Whether `registered` is the registered name of a `my` type: `C\0<id>`, or
/// `P::C\0<id>` where a scope of package `P` declares it. `C\0<id>::D` is a
/// type of the package `C`.
// Cost: O(n), n = its length.
pub fn is_lexical_type_key(registered: &str) -> bool {
    registered
        .rsplit_once('\u{0}')
        .is_some_and(|(_, id)| !id.contains("::"))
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

    // Cost: O(1).
    #[inline]
    fn written_type(&self) -> Option<&str> {
        Some(self.get::<ParamSlot>()?.written_type.get()?)
    }

    // Cost: O(n), n = length of `registered`.
    fn set_written_type(&self, registered: &str) {
        if let Some(slot) = self.get_or_init(ParamSlot::default) {
            slot.written_type.get_or_init(|| registered.into());
        }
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

/// The bytes are the length of the written type's name (`u32`, little endian),
/// the name, then the chunks; either may be empty.
// Cost: O(n), n = size of the chunks and the name.
fn encode_param_slot(value: &HostAny) -> Option<Vec<u8>> {
    let slot = value.downcast_ref::<ParamSlot>()?;
    if !crate::precomp_codec::param_chunks_encoding_active() {
        return None;
    }
    let written = slot.written_type.get().map_or("", |name| name);
    let chunks = match slot.get() {
        Some(chunks) => crate::precomp_codec::encode_nested(chunks).ok()?,
        None if written.is_empty() => return None,
        None => Vec::new(),
    };
    let mut bytes = Vec::with_capacity(4 + written.len() + chunks.len());
    bytes.extend_from_slice(&u32::try_from(written.len()).ok()?.to_le_bytes());
    bytes.extend_from_slice(written.as_bytes());
    bytes.extend_from_slice(&chunks);
    Some(bytes)
}

// Cost: O(n), n = `bytes` (copied once).
fn decode_param_slot(bytes: Vec<u8>) -> Option<Arc<HostAny>> {
    // Outside a codec decode there is no symbol table to read the bytes
    // with, and the cell starts empty, as before.
    let symbols = crate::precomp_codec::current_decode_symbols()?;
    let (len, rest) = bytes.split_first_chunk::<4>()?;
    let len = usize::try_from(u32::from_le_bytes(*len)).ok()?;
    let (written, chunks) = rest.split_at_checked(len)?;
    let slot = ParamSlot {
        written_type: OnceLock::new(),
        chunks: OnceLock::new(),
        encoded: (!chunks.is_empty()).then(|| EncodedChunks {
            bytes: chunks.into(),
            symbols,
        }),
    };
    if !written.is_empty() {
        let written = std::str::from_utf8(written).ok()?;
        slot.written_type.get_or_init(|| written.into());
    }
    Some(Arc::new(slot))
}

/// Make parameter cells encode through the precompilation codec. Called by
/// the codec's entry points before they serialize or deserialize a tree.
// Cost: O(1).
#[inline]
pub fn install_codec() {
    crate::ast::host_slot::install_host_cell_codec(&PARAM_CODEC);
}
