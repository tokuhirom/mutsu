//! The data an opcode carries for a site the compiler settled up front, kept
//! below the bytecode so `opcode` does not name the runtime, the TRIR or the
//! VM for its own payload types (#10779). What *runs* a site stays with its
//! subsystem: `runtime::nqp_attr` (the attribute ops),
//! `trir::class_operand` (a class operand's resolution) and
//! `vm::vm_handler_snapshot` (the inline handler's function table).

use crate::opcode::CompiledCode;
use crate::symbol::Symbol;
use std::sync::{Arc, OnceLock};

/// An `nqp::getattr`/`bindattr` attribute-name operand, resolved once.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub(crate) struct NqpAttrName {
    /// The operand as written (`'$!storage'`).
    pub(crate) name: Symbol,
    /// The key a read probes first: the name without its twigil, the key
    /// mutsu's instance maps store it under (see `nqp_attr_bare`).
    pub(crate) read_key: Symbol,
    /// The key a bind writes: every leading sigil and twigil stripped (see
    /// `nqp_bindattr_value`). `None` for a name that strips to nothing, which
    /// the bind reports as an error.
    pub(crate) write_key: Option<Symbol>,
    /// The name is `$!storage` / `$!reified` (any sigil): a container's
    /// element store, which a Map/List subclass instance keeps outside its
    /// attribute store, so only the generic body answers it.
    pub(crate) container_storage: bool,
    /// The name is `$!do` or `$!signature`: on a code object it is the
    /// routine's body or bound signature (`runtime::code_do_attr`); or it is
    /// `@!BUILDPLAN` / `@!BUILDALLPLAN`, a class HOW's construction plan
    /// (`runtime::buildplan_attr`). Only the interpreter can answer either.
    pub(crate) code_do: bool,
}
/// Which of an attribute op's four forms a site is: the plain op, or its
/// `_i` / `_n` / `_s` native variant.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub(crate) enum NqpAttrConv {
    Obj,
    Int,
    Num,
    Str,
}
/// What an untyped `OpCode::NqpAttrC` site does with its resolved name.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub(crate) enum NqpAttrSiteKind {
    /// `getattr` / `getattr_{i,n,s}`: push the attribute.
    Get,
    /// `bindattr` / `bindattr_{i,n,s}`: push the stored value.
    Bind,
    /// `p6bindattrinvres`: push the invocant.
    BindInvres,
}
/// An untyped-VM attribute-op site whose name operand is a string literal
/// (ADR-0121 D3): everything the generic op re-derives from its operands on
/// each call, settled when the site is compiled. The TRIR twin is
/// `TrOp::GetAttrC` / `TrOp::BindAttrC`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub(crate) struct NqpAttrSite {
    pub(crate) name: NqpAttrName,
    pub(crate) conv: NqpAttrConv,
    pub(crate) kind: NqpAttrSiteKind,
}
/// The payload of `OpCode::NqpAttrC`: the resolved site, and its class
/// operand when that was a plain bareword (folded off the stack and
/// remembered per registry write generation, see
/// [`ClassOperandSite`]).
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub(crate) struct NqpAttrCSite {
    pub(crate) site: NqpAttrSite,
    pub(crate) class: Option<ClassOperandSite>,
}
/// One class-operand site: the name, and the type object it last resolved to
/// with the registry write generation it was resolved under.
#[derive(Debug)]
pub(crate) struct ClassOperandSite {
    pub(crate) name: Symbol,
    /// Only the operand's effect is owed (an attribute op's class operand),
    /// so any type object it resolved to may be remembered.
    pub(crate) effect_only: bool,
    cache: std::sync::Mutex<Option<(u64, Symbol)>>,
}

impl ClassOperandSite {
    /// The class operand of an attribute op, whose value is ignored.
    pub(crate) fn new(name: Symbol) -> Self {
        Self::with(name, true)
    }

    /// A bareword term whose value is used.
    pub(crate) fn term(name: Symbol) -> Self {
        Self::with(name, false)
    }

    fn with(name: Symbol, effect_only: bool) -> Self {
        Self {
            name,
            effect_only,
            cache: std::sync::Mutex::new(None),
        }
    }

    /// Whether a resolution that answered type object `sym` may be
    /// remembered.
    // Cost: O(1).
    pub(crate) fn rememberable(&self, sym: Symbol) -> bool {
        self.effect_only || sym == self.name
    }

    /// The type object this site resolved to under generation `generation`.
    // Cost: O(1).
    pub(crate) fn cached(&self, generation: u64) -> Option<Symbol> {
        match *self.cache.lock().ok()? {
            Some((g, sym)) if g == generation => Some(sym),
            _ => None,
        }
    }

    /// Remember that the name resolved to type object `sym` under
    /// `generation` (read before the resolution ran, so a resolution that
    /// itself declared something is not remembered past it).
    // Cost: O(1).
    pub(crate) fn remember(&self, generation: u64, sym: Symbol) {
        if let Ok(mut c) = self.cache.lock() {
            *c = Some((generation, sym));
        }
    }
}

impl Clone for ClassOperandSite {
    /// A copied site starts cold.
    fn clone(&self) -> Self {
        Self::with(self.name, self.effect_only)
    }
}
/// The lazily-taken shared copy of the [`CompiledCode`] that holds this cell.
///
/// Cloning a `CompiledCode` yields an EMPTY cell: the clone is a separate
/// value that may be mutated before it runs, so it must not inherit a copy of
/// the original.
#[derive(Default)]
pub(crate) struct CodeSnapshot(OnceLock<Arc<CompiledCode>>);

impl Clone for CodeSnapshot {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl std::fmt::Debug for CodeSnapshot {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("CodeSnapshot")
    }
}

impl CompiledCode {
    /// An owned copy of this code for an inline handler entry.
    // Cost: O(1) once taken; the first call per code object is O(c),
    // c = ops + constants.
    pub(crate) fn shared_snapshot(&self) -> Arc<CompiledCode> {
        if let Some(snapshot) = self.handler_snapshot.0.get() {
            // A chunk that grew after the copy was taken (it only ever grows)
            // is not served the stale copy; it pays a fresh clone instead.
            if snapshot.ops.len() == self.ops.len()
                && snapshot.constants.len() == self.constants.len()
            {
                return snapshot.clone();
            }
            return Arc::new(self.clone());
        }
        let fresh = Arc::new(self.clone());
        let _ = self.handler_snapshot.0.set(fresh.clone());
        fresh
    }
}
