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
pub struct NqpAttrName {
    /// The operand as written (`'$!storage'`).
    pub name: Symbol,
    /// The key a read probes first: the name without its twigil, the key
    /// mutsu's instance maps store it under (see `nqp_attr_bare`).
    pub read_key: Symbol,
    /// The key a bind writes: every leading sigil and twigil stripped (see
    /// `nqp_bindattr_value`). `None` for a name that strips to nothing, which
    /// the bind reports as an error.
    pub write_key: Option<Symbol>,
    /// The name is `$!storage` / `$!reified` (any sigil): a container's
    /// element store, which a Map/List subclass instance keeps outside its
    /// attribute store, so only the generic body answers it.
    pub container_storage: bool,
    /// The name is `$!do` or `$!signature`: on a code object it is the
    /// routine's body or bound signature (`runtime::code_do_attr`); or it is
    /// `@!BUILDPLAN` / `@!BUILDALLPLAN`, a class HOW's construction plan
    /// (`runtime::buildplan_attr`); or `$!dynamic_context`, the dynamic scope a
    /// promise carries (`runtime::promise_dynamic_scope`). Only the
    /// interpreter can answer any of them.
    pub code_do: bool,
}
/// Which of an attribute op's four forms a site is: the plain op, or its
/// `_i` / `_n` / `_s` native variant.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum NqpAttrConv {
    Obj,
    Int,
    Num,
    Str,
}
/// What an untyped `OpCode::NqpAttrC` site does with its resolved name.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum NqpAttrSiteKind {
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
pub struct NqpAttrSite {
    pub name: NqpAttrName,
    pub conv: NqpAttrConv,
    pub kind: NqpAttrSiteKind,
}
/// The payload of `OpCode::NqpAttrC`: the resolved site, and its class
/// operand when that was a plain bareword (folded off the stack and
/// remembered per registry write generation, see
/// [`ClassOperandSite`]).
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct NqpAttrCSite {
    pub site: NqpAttrSite,
    pub class: Option<ClassOperandSite>,
}
/// Where a [`ClassOperandSite`]'s name is looked up from.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub enum ClassOperandScope {
    /// The running `env` frame is the reading code's own (a bytecode body).
    Frame,
    /// A TRIR routine, which has no `env` frame: the running one is its
    /// caller's, and declares nothing of the routine's.
    Routine,
    /// As `Routine`, for a routine declared at a compunit's top level, whose
    /// lexical outer is the unit and none of its callers.
    UnitRoutine,
}

/// One class-operand site: the name, and the type object it last resolved to
/// with the registry write generation it was resolved under.
#[derive(Debug)]
pub struct ClassOperandSite {
    pub name: Symbol,
    /// `name`'s term-namespace storage key, which a term's memo check probes
    /// every execution (computed once here, #22816).
    pub term_key: Symbol,
    /// Only the operand's effect is owed (an attribute op's class operand),
    /// so any type object it resolved to may be remembered.
    pub effect_only: bool,
    /// The scope the name is looked up from.
    pub scope: ClassOperandScope,
    /// The type or enum key the name means where it is written, by the name
    /// the registry has it under (as `CompiledCode::written_type_words`).
    pub written: Option<Symbol>,
    /// The registry write generation the memo was taken under (0: none) and
    /// the type object it answered, read and written as a sequence lock:
    /// `remember` clears the generation, stores the symbol, then publishes
    /// the generation; `cached` trusts the symbol only when it reads the
    /// same generation before and after it.
    cache_generation: std::sync::atomic::AtomicU64,
    cache_sym: std::sync::atomic::AtomicU32,
}

/// The key `nqp::getattr` probes first for `name`: the name without its
/// twigil, the key mutsu's instance maps store an attribute under.
// Cost: O(1).
pub fn nqp_attr_bare(name: &str) -> &str {
    name.strip_prefix("$!")
        .or_else(|| name.strip_prefix("@!"))
        .or_else(|| name.strip_prefix("%!"))
        .or_else(|| name.strip_prefix("&!"))
        .unwrap_or(name)
}

impl NqpAttrName {
    // Cost: O(n), n = chars of the name; paid once per compiled site.
    pub fn new(name: &str) -> Self {
        let write = name
            .trim_start_matches(['$', '@', '%', '&'])
            .trim_start_matches(['!', '.']);
        Self {
            name: Symbol::intern(name),
            read_key: Symbol::intern(nqp_attr_bare(name)),
            write_key: (!write.is_empty()).then(|| Symbol::intern(write)),
            container_storage: matches!(write, "storage" | "reified" | "descriptor"),
            code_do: matches!(
                name,
                "$!do" | "$!signature" | "$!dynamic_context" | "@!BUILDPLAN" | "@!BUILDALLPLAN"
            ),
        }
    }
}

impl NqpAttrConv {
    /// The form of op `op` (`getattr_i`, `bindattr`, ...).
    pub fn of_op(op: &str) -> Self {
        if op.ends_with("_i") {
            Self::Int
        } else if op.ends_with("_n") {
            Self::Num
        } else if op.ends_with("_s") {
            Self::Str
        } else {
            Self::Obj
        }
    }

    /// The bind op of this form, as an error message names it.
    pub fn bind_op(self) -> &'static str {
        match self {
            Self::Obj => "bindattr",
            Self::Int => "bindattr_i",
            Self::Num => "bindattr_n",
            Self::Str => "bindattr_s",
        }
    }
}

impl NqpAttrSite {
    /// The site for op `op` called with `argc` operands whose third is the
    /// literal `name`. `None`: not an attribute op, or the operand count is
    /// not the op's, and the site keeps the generic dispatch.
    // Cost: O(n), n = chars of the name; paid once per compiled site.
    pub fn of_op(op: &str, argc: usize, name: &str) -> Option<Self> {
        // A Match's `$!made` is the match's `.made`, which only the generic op
        // (with the interpreter at hand) writes (#16888).
        if name == "$!made" {
            return None;
        }
        let kind = match (op, argc) {
            ("getattr" | "getattr_i" | "getattr_n" | "getattr_s", 3) => NqpAttrSiteKind::Get,
            ("bindattr" | "bindattr_i" | "bindattr_n" | "bindattr_s", 4) => NqpAttrSiteKind::Bind,
            ("p6bindattrinvres", 4) => NqpAttrSiteKind::BindInvres,
            _ => return None,
        };
        Some(Self {
            name: NqpAttrName::new(name),
            // `p6bindattrinvres` stores its value as given, like `bindattr`.
            conv: NqpAttrConv::of_op(op),
            kind,
        })
    }

    /// Operands the site leaves on the stack: the literal name is not one.
    pub fn operands(self) -> usize {
        match self.kind {
            NqpAttrSiteKind::Get => 2,
            NqpAttrSiteKind::Bind | NqpAttrSiteKind::BindInvres => 3,
        }
    }

    /// The op's name, as `use fatal` and error messages spell it.
    pub fn op_name(self) -> &'static str {
        match self.kind {
            NqpAttrSiteKind::Get => match self.conv {
                NqpAttrConv::Obj => "getattr",
                NqpAttrConv::Int => "getattr_i",
                NqpAttrConv::Num => "getattr_n",
                NqpAttrConv::Str => "getattr_s",
            },
            NqpAttrSiteKind::Bind => self.conv.bind_op(),
            NqpAttrSiteKind::BindInvres => "p6bindattrinvres",
        }
    }
}

impl ClassOperandSite {
    /// The class operand of an attribute op, whose value is ignored.
    pub fn new(name: Symbol) -> Self {
        Self::with(name, true, ClassOperandScope::Frame)
    }

    /// A bareword term whose value is used.
    pub fn term(name: Symbol) -> Self {
        Self::with(name, false, ClassOperandScope::Frame)
    }

    /// This site, read from `scope`.
    pub fn in_scope(self, scope: ClassOperandScope) -> Self {
        Self { scope, ..self }
    }

    /// This site, for a name that means `written` where it is written.
    pub fn naming(self, written: Option<Symbol>) -> Self {
        Self { written, ..self }
    }

    fn with(name: Symbol, effect_only: bool, scope: ClassOperandScope) -> Self {
        Self {
            name,
            term_key: crate::term_names::term_key_sym(name),
            effect_only,
            scope,
            written: None,
            cache_generation: std::sync::atomic::AtomicU64::new(0),
            cache_sym: std::sync::atomic::AtomicU32::new(0),
        }
    }

    /// Whether a resolution that answered type object `sym` may be
    /// remembered.
    // Cost: O(1).
    pub fn rememberable(&self, sym: Symbol) -> bool {
        self.effect_only || sym == self.name
    }

    /// The type object this site resolved to under generation `generation`.
    // Cost: O(1).
    #[inline]
    pub fn cached(&self, generation: u64) -> Option<Symbol> {
        use std::sync::atomic::Ordering;
        if generation == 0 || self.cache_generation.load(Ordering::Acquire) != generation {
            return None;
        }
        let raw = self.cache_sym.load(Ordering::Acquire);
        (self.cache_generation.load(Ordering::Acquire) == generation).then(|| Symbol::from_raw(raw))
    }

    /// Remember that the name resolved to type object `sym` under
    /// `generation` (read before the resolution ran, so a resolution that
    /// itself declared something is not remembered past it).
    // Cost: O(1).
    pub fn remember(&self, generation: u64, sym: Symbol) {
        use std::sync::atomic::Ordering;
        self.cache_generation.store(0, Ordering::Release);
        self.cache_sym.store(sym.raw(), Ordering::Release);
        self.cache_generation.store(generation, Ordering::Release);
    }
}

impl Clone for ClassOperandSite {
    /// A copied site starts cold.
    fn clone(&self) -> Self {
        Self::with(self.name, self.effect_only, self.scope).naming(self.written)
    }
}
/// The lazily-taken shared copy of the [`CompiledCode`] that holds this cell.
///
/// Cloning a `CompiledCode` yields an EMPTY cell: the clone is a separate
/// value that may be mutated before it runs, so it must not inherit a copy of
/// the original.
#[derive(Default)]
pub struct CodeSnapshot(OnceLock<Arc<CompiledCode>>);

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
    pub fn shared_snapshot(&self) -> Arc<CompiledCode> {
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
