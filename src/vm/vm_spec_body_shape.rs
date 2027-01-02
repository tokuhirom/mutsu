//! Helpers of the spec-body compiler (`vm_spec_body`): name and type-spec
//! tests and the stack effect of each op.

use super::vm_spec_body::SOp;
use super::*;
use crate::symbol::Symbol;

/// A zero-argument method name a built-in answers for every value
/// (`.defined`, `.sqrt`, `.VAR`): not a generated accessor. `.Str` is not
/// among them: an object's own `method Str` is called, and a string's is the
/// string (`SOp::Accessor`).
// Cost: O(1).
pub(super) fn is_builtin_answer(name: Symbol) -> bool {
    crate::sym_in!(
        name,
        "sqrt" | "defined" | "VAR" | "WHAT" | "Bool" | "gist" | "made" | "ast"
    )
}

/// `(values taken, values given)` of `s`.
// Cost: O(1).
pub(super) fn stack_effect(s: SOp) -> (usize, usize) {
    match s {
        SOp::Const(_)
        | SOp::Nil
        | SOp::Bool(_)
        | SOp::Param(_)
        | SOp::ParamCell(_)
        | SOp::Named(_)
        | SOp::CodeParam(_)
        | SOp::ImportWord { .. }
        | SOp::SelfValue
        | SOp::Attr(_)
        | SOp::Upvalue(_)
        | SOp::Free(_)
        | SOp::KeyUpvalue { .. }
        | SOp::AttrIndex { .. }
        | SOp::LocalGet(_)
        | SOp::TopicCell(_)
        | SOp::BareWord(_)
        | SOp::HashVar(_)
        | SOp::CArrayNew { .. }
        | SOp::TermType(_)
        | SOp::KeywordTerm(_)
        | SOp::Capture(_)
        | SOp::CodeArgPlain(_)
        | SOp::AttrElems(_)
        | SOp::AttrStep { .. }
        | SOp::AttrMeta(..)
        | SOp::LitMatch(..)
        | SOp::MatchCapture(..)
        | SOp::MatchNamed(..)
        | SOp::LocalMeta(..) => (0, 1),
        SOp::TypeCheck { .. }
        | SOp::TypeMatch { .. }
        | SOp::MatchNums { .. }
        | SOp::MatchTruth { .. }
        | SOp::MatchKeep { .. }
        | SOp::NumMethod(_)
        | SOp::Itemize
        | SOp::Fatalize { .. }
        | SOp::SlipArg
        | SOp::Unscalar
        | SOp::PlainList
        | SOp::OwnElemStep { .. }
        | SOp::OwnDelete(_)
        | SOp::AttrElemStep { .. }
        | SOp::AttrDelete(_)
        | SOp::IntRange { upto: true, .. } => (1, 1),
        SOp::IntRange { upto: false, .. } => (2, 1),
        SOp::ValuesChain { arity, .. } => (usize::from(arity) + 1, 1),
        SOp::HashDeclList { n, .. } => (usize::from(n), 0),
        SOp::ListPair { .. }
        | SOp::AttrElemStore(_)
        | SOp::AttrHashStore(_)
        | SOp::IndexArgCode(_)
        | SOp::HashStore(_)
        | SOp::CArrayNewOf
        | SOp::CArrayStore(_) => (2, 1),
        SOp::HashRowStore(_) | SOp::ChainStore { .. } => (3, 1),
        // (The region's value is accounted for by its own ops.)
        SOp::Deopt
        | SOp::AttrClear(_)
        | SOp::Try(_)
        | SOp::SlipCallee(_)
        | SOp::AttrCodeArg { .. }
        | SOp::ClearSource
        | SOp::Nop => (0, 0),
        SOp::AttrPush(_)
        | SOp::AttrHashAssign(_)
        | SOp::AttrArrayAssign(_)
        | SOp::ArrayDecl { .. }
        | SOp::MapDecl { .. } => (1, 0),
        SOp::Accessor(..)
        | SOp::MapValue { .. }
        | SOp::IndexUpvalue { .. }
        | SOp::AttrPushValue(_)
        | SOp::AttrTake(..)
        | SOp::MatchValue(_)
        | SOp::NoArrayShare
        | SOp::Decont
        | SOp::DecontResult
        | SOp::Not
        | SOp::Negate
        | SOp::StrOf
        | SOp::NumOf
        | SOp::Truthy
        | SOp::Reduce { .. }
        | SOp::HyperScalar(_)
        | SOp::WhichJoin(_)
        | SOp::SlipList
        | SOp::PosArg
        | SOp::RoCell(_)
        | SOp::Defined
        | SOp::Made
        | SOp::Make { .. } => (1, 1),
        SOp::NoRwBind(_) | SOp::NoAttrRw => (0, 0),
        SOp::AttrStore(_)
        | SOp::LocalSet(_)
        | SOp::ConcatLocal { .. }
        | SOp::TempSet(_)
        | SOp::SeedSet { .. }
        | SOp::SlipRefill(_)
        | SOp::Pop
        | SOp::NoSlip
        | SOp::Sink
        | SOp::JumpIfFalse(_)
        | SOp::Ret => (1, 0),
        SOp::Arith(_)
        | SOp::MinMax(_)
        | SOp::Concat
        | SOp::ElemOf
        | SOp::ListRepeat { .. }
        | SOp::Divide(_)
        | SOp::NumCmp(_)
        | SOp::Order(_)
        | SOp::StrCmp(_)
        | SOp::Index
        | SOp::Slice { .. }
        | SOp::IndexKey
        | SOp::IndexRecv(_)
        | SOp::IndexCells
        | SOp::ExistsKey(_) => (2, 1),
        SOp::CallSub { arity, .. }
        | SOp::CallImport { arity, .. }
        | SOp::CallPure { arity, .. } => (usize::from(arity), 1),
        SOp::ValueArg(_) => (1, 1),
        SOp::WhileStart(_) => (0, 0),
        SOp::WhileTest(_) => (1, 0),
        SOp::Call { arity, .. } | SOp::CallValue { arity, .. } | SOp::New { arity, .. } => {
            (usize::from(arity) + 1, 1)
        }
        // The callee is the receiver's attribute, not a stack value.
        SOp::CallAttrCode { arity, .. } => (usize::from(arity), 1),
        SOp::Dup => (1, 2),
        SOp::Nip => (2, 1),
        SOp::StrCmpRead { .. } => (0, 1),
        SOp::ReplaceBelow(n) => (usize::from(n) + 1, usize::from(n)),
        SOp::DecontBelow(n) => (usize::from(n) + 1, usize::from(n) + 1),
        SOp::AccessorElemStore { .. } => (5, 1),
        SOp::VarTarget => (1, 1),
        SOp::SubscriptAdverb { lexchain, .. } => (5 + usize::from(lexchain), 1),
        SOp::AggAccessor(..) => (1, 1),
        SOp::IndexArgKey(_) => (2, 1),
        SOp::ForStart { takes, .. } => (usize::from(takes), 0),
        SOp::ForNext { .. } | SOp::ForLast(_) => (0, 0),
        SOp::JumpIfTrue(_) | SOp::JumpIfDefined(_) => (1, 1),
        SOp::LocalStep(..) => (0, 0),
        SOp::Destructure { .. } => (1, 0),
        SOp::ItemOf => (1, 1),
        SOp::OwnElemStore(_) => (2, 1),
        SOp::ArrayRefill { keep, .. } | SOp::OwnPush { keep, .. } => (1, usize::from(keep)),
        SOp::RealArray(n) | SOp::CommaList(n) | SOp::Join(n) => (usize::from(n), 1),
        SOp::VarCell { .. } | SOp::AttrCell(_) | SOp::MetaSeed(_) => (1, 1),
        SOp::FreePush(_) | SOp::FreeHashStore(_) => (2, 1),
        SOp::Jump(_) | SOp::NoOpImport { .. } => (0, 0),
        SOp::NamedPair | SOp::PairOf { .. } => (2, 1),
        SOp::MakeHash(n) => (2 * usize::from(n), 1),
        SOp::FromEnd { .. } => (1, 1),
        SOp::HashDecl(_) => (1, 0),
        SOp::ListElem | SOp::CallSpread(_) => (2, 1),
        SOp::SpanSlip { .. } => (1, 1),
        SOp::BeginValue(_) => (0, 1),
    }
}

/// The run-local index of the declared slot `slot`.
// Cost: O(k), k = declared locals (at most `MAX_SPEC_LOCALS`).
pub(super) fn local_index(declared: &[u32], slot: u32) -> Option<u8> {
    u8::try_from(declared.iter().position(|s| *s == slot)?).ok()
}

/// A `$` scalar's local name (stored without its sigil), not an aggregate,
/// a code variable or a twigilled name.
// Cost: O(1).
pub(super) fn plain_scalar_name(name: &str) -> bool {
    name.chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_')
}

/// A value of kind `k` passes or fails a nominal type check (a class, a core
/// type, a smiley) by its kind, or for an instance or type object by its
/// class, alone: no contents, wrapper or container to look into.
// Cost: O(1).
pub(super) fn kind_fixes_type_check(k: u32) -> bool {
    use crate::opcode::spec_profile as sp;
    matches!(
        k,
        sp::KIND_INT
            | sp::KIND_NUM
            | sp::KIND_STR
            | sp::KIND_BOOL
            | sp::KIND_RAT
            | sp::KIND_BIGINT
            | sp::KIND_NIL
    ) || (k != sp::KIND_MEGAMORPHIC && k & (sp::KIND_INSTANCE | sp::KIND_TYPE) != 0)
}

/// A return spec that names a type, maybe with a smiley (`Node:D`,
/// `Bool:D`, `Foo::Bar`), or a typed `CArray` (`CArray[Str]`), whose
/// element type is part of its objects' class: no coercion, other
/// parameterization, literal or `where`.
// Cost: O(len).
pub(super) fn nominal_return_spec(spec: &str) -> bool {
    let spec = spec
        .strip_prefix("NativeCall::Types::")
        .unwrap_or(spec)
        .strip_prefix("CArray[")
        .and_then(|s| s.strip_suffix(']'))
        .unwrap_or(spec);
    spec.starts_with(|c: char| c.is_ascii_uppercase())
        && spec
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, ':' | '-' | '_'))
}

/// What a method's return spec (`--> T`) asks of a compiled body's result.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SpecReturn {
    /// No return spec.
    Plain,
    /// `--> Nil`: the result is `Nil`, whatever the body's value.
    Nil,
    /// A nominal type, maybe with a smiley (`--> Node:D`): the frame's
    /// check (`finalize_planned_return`) passes the value unchanged or
    /// refuses it.
    Checked,
}

/// The `Call` op of the method call at body op `at`: its method name as the
/// call site keys it (`site_method_sym`, a private call's `!` included).
// Cost: O(1).
/// Whether body op `at` is `.new` on the value below its arguments with
/// only named arguments, or none (`Class.new`).
// Cost: O(a), a = arguments.
pub(super) fn spec_ctor_site(body: &CompiledCode, at: usize) -> bool {
    super::vm_method_kernel_ctor::ctor_call(body, at).is_some()
        || mixed_ctor_site(body, at)
        || matches!(
            body.ops.get(at),
            Some(OpCode::CallMethodMut {
                name_idx,
                arity: 0,
                target_slot: None,
                modifier_idx: None,
                quoted: false,
                named_spec_idx: None,
                ..
            }) if body.const_sym(*name_idx) == crate::symbol::wk::new_method()
        )
}

/// `Class.new(...)` whose arguments are all named, some out of band (the
/// site's named-argument spec) and the rest Pairs on the stack
/// (`key => @a[*-1]`, `MakeNamedArg`): `SOp::New` checks the rest at run
/// time.
// Cost: O(a), a = arguments.
fn mixed_ctor_site(body: &CompiledCode, at: usize) -> bool {
    let Some(&OpCode::CallMethodMut {
        name_idx,
        arity,
        target_slot: None,
        modifier_idx: None,
        quoted: false,
        named_spec_idx,
        ..
    }) = body.ops.get(at)
    else {
        return false;
    };
    let args_named = match named_spec_idx {
        Some(spec_idx) => body
            .named_arg_specs
            .get(spec_idx as usize)
            .is_some_and(|spec| spec.entries.iter().all(|e| e.pos < arity)),
        // `Class.new(k => e)`: one argument, a named Pair.
        None => {
            arity == 1
                && at > 0
                && matches!(
                    body.ops.get(at - 1),
                    Some(OpCode::MakeNamedArg {
                        readonly: false,
                        lazy: false
                    })
                )
        }
    };
    body.const_sym(name_idx) == crate::symbol::wk::new_method()
        && arity as usize <= super::vm_method_kernel_ctor::MAX_CTOR_ARGS
        && args_named
}

pub(super) fn call_op(
    body: &CompiledCode,
    at: usize,
    name_idx: u32,
    modifier_idx: Option<u32>,
    arity: u32,
) -> Option<SOp> {
    let method = super::vm_method_site_ic_late::site_method_sym(body, name_idx, modifier_idx)?;
    Some(SOp::Call {
        at: u16::try_from(at).ok()?,
        arity: u8::try_from(arity).ok()?,
        method,
    })
}

/// The S3 ops past the call ops: guards a body passes while the program
/// keeps the shape the body was compiled for, and calls of a code value.
/// `None` for any other op.
// Cost: O(1).
pub(super) fn guard_op(
    body: &CompiledCode,
    op: &OpCode,
    at: usize,
    code_params: &super::vm_spec_param_code::CodeParams,
) -> Option<SOp> {
    Some(match op {
        OpCode::ReadonlyParamCellTyped(t) => {
            body.constants.get(*t as usize)?;
            SOp::RoCell(*t)
        }
        OpCode::MarkRwArgRefContextCallee(mark)
            if matches!(
                mark.callee,
                crate::opcode::RwArgCallee::Method { name_idx }
                    if !matches!(
                        crate::vm::vm_value_helpers::const_str(body, name_idx),
                        "BIND-POS" | "BIND-KEY" | "int-bounds" | "set_value"
                    )
            ) =>
        {
            SOp::NoRwBind(u16::try_from(at).ok()?)
        }
        OpCode::ResolveAttrRwCandidate(_) => SOp::NoAttrRw,
        OpCode::UptoRange | OpCode::MakeRange | OpCode::MakeRangeExcl => SOp::IntRange {
            upto: matches!(op, OpCode::UptoRange),
            excl: !matches!(op, OpCode::MakeRange),
        },
        // A plain value needs no answer about the callee.
        OpCode::SinkPopCall(_) => SOp::Sink,
        OpCode::ClearElementSource => SOp::ClearSource,
        OpCode::FatalizeCallResult | OpCode::ThrowIfFailure => SOp::Fatalize {
            at: u16::try_from(at).ok()?,
            any: matches!(op, OpCode::FatalizeCallResult),
        },
        OpCode::GetBareWord(idx, _) => {
            body.constants.get(*idx as usize)?;
            SOp::BareWord(*idx)
        }
        OpCode::CallFunc { .. } if subscript_adverb_call(body, at).is_some() => {
            subscript_adverb_call(body, at)?
        }
        OpCode::IndexArgRef(m)
            if !m.is_positional
                && matches!(
                    m.mark.callee,
                    crate::opcode::RwArgCallee::Method { name_idx }
                        if !matches!(
                            crate::vm::vm_value_helpers::const_str(body, name_idx),
                            "BIND-POS" | "BIND-KEY" | "int-bounds" | "set_value"
                        )
                        // `Pair.new($k, %h{$i})` keeps the element's container.
                        && !(m.mark.positional == 1
                            && body.const_sym(name_idx) == crate::symbol::wk::new_method())
                ) =>
        {
            SOp::IndexArgKey(u16::try_from(at).ok()?)
        }
        // The VarRef of `$v.acc{$k} = e`'s target, followed by the
        // accessor's name: only the element store's call consumes it.
        OpCode::WrapVarRef { .. }
            if matches!(
                body.ops.get(at + 1..at + 3),
                Some([OpCode::LoadConst(c), OpCode::ContainerizePair])
                    if body.constants.get(*c as usize).is_some_and(|v| v.is_str_value())
            ) =>
        {
            SOp::VarTarget
        }
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        }
        | OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        } if body.const_sym(*name_idx) == crate::sym!("defined") => SOp::Defined,
        // (A site whose arguments' sources are not inert takes only the
        // Pair-free lane, which runs no user code: `spec_new`.)
        OpCode::CallMethodMut { arity, .. } if spec_ctor_site(body, at) => SOp::New {
            at: u16::try_from(at).ok()?,
            arity: u8::try_from(*arity).ok()?,
        },
        OpCode::Index {
            is_positional: true,
        } => SOp::Index,
        OpCode::Index {
            is_positional: false,
        } => SOp::IndexKey,
        OpCode::IndexInvocantRef {
            is_positional: true,
            vivify: false,
            slice_cells: true,
            cell: false,
        } => SOp::IndexCells,
        OpCode::IndexInvocantRef {
            is_positional,
            vivify: false,
            cell: false,
            ..
        } => SOp::IndexRecv(*is_positional),
        OpCode::Itemize | OpCode::ItemizeArg => SOp::Itemize,
        // `{$k}:exists` / `{$k}:!exists`: no argument, no zen, no secondary
        // adverb, an associative subscript.
        OpCode::ExistsIndexAdv(flags)
            if flags & !1 == crate::opcode::SubscriptKind::Associative.to_flag_bits() =>
        {
            SOp::ExistsKey(flags & 1 != 0)
        }
        OpCode::CallOnCodeVar { arity, .. }
            if super::vm_spec_slip_call::is_attr_code_call(body, Some(op), code_params) =>
        {
            SOp::CallAttrCode {
                at: u16::try_from(at).ok()?,
                arity: u8::try_from(*arity).ok()?,
            }
        }
        OpCode::CallOnValue {
            arity,
            arg_sources_idx: None,
            bare_args: true,
        } => SOp::CallValue {
            at: u16::try_from(at).ok()?,
            arity: u8::try_from(*arity).ok()?,
        },
        _ => return None,
    })
}

/// The argument-source constant `idx` of `body` names no variable: every
/// argument is a value, so a construction has no caller variable to bind.
// Cost: O(a), a = arguments.
pub(super) fn arg_sources_inert(body: &CompiledCode, idx: u32) -> bool {
    body.constants
        .get(idx as usize)
        .and_then(|c| c.as_list_items())
        .is_some_and(|items| items.iter().all(|v| v.as_bool() == Some(false)))
}

/// The ops of a grammar action's body (`method m($/)`, `match_param`):
/// `$<key>`, `.made` and `make`. `None` for any other op.
// Cost: O(1).
pub(super) fn action_op(
    body: &CompiledCode,
    op: &OpCode,
    (at, match_param): (usize, bool),
) -> Option<SOp> {
    Some(match op {
        OpCode::GetCaptureVar(idx, None)
            if match_param
                && crate::vm::vm_value_helpers::const_str(body, *idx)
                    .strip_prefix('<')
                    .is_some_and(|k| k.ends_with('>')) =>
        {
            SOp::Capture(*idx)
        }
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        }
        | OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        } if crate::sym_in!(body.const_sym(*name_idx), "made" | "ast") => SOp::Made,
        OpCode::CallFunc {
            name_idx,
            arity: 1,
            arg_sources_idx: None,
            ..
        } if match_param && body.const_sym(*name_idx) == crate::sym!("make") => SOp::Make {
            at: u16::try_from(at).ok()?,
            chain: match at.checked_sub(1).and_then(|p| body.ops.get(p)) {
                Some(OpCode::LexImportCall { chain_idx }) => *chain_idx,
                _ => u32::MAX,
            },
        },
        _ => return None,
    })
}

/// `k` when body ops `at..at + 3` are `.values[k]` with a literal `k`
/// (`$/.values[0].made` in grammar actions), in a body taking `$/`.
// Cost: O(1).
pub(super) fn match_value_at(body: &CompiledCode, at: usize, match_param: bool) -> Option<u16> {
    if !match_param {
        return None;
    }
    let [
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        },
        OpCode::LoadConst(k),
        OpCode::IndexInvocantRef {
            is_positional: true,
            vivify: false,
            slice_cells: false,
            cell: false,
        },
    ] = body.ops.get(at..at + 3)?
    else {
        return None;
    };
    if body.const_sym(*name_idx) != crate::sym!("values") {
        return None;
    }
    u16::try_from(body.constants.get(*k as usize)?.as_int()?).ok()
}

/// `make`'s rw-argument marker (`MarkRwArgRefContext` naming `make`), or
/// the lexical-import probe before a compiled `make` call (the `Make` op
/// checks the chain itself).
// Cost: O(1).
pub(super) fn folds_into_make(
    body: &CompiledCode,
    op: &OpCode,
    (at, match_param): (usize, bool),
) -> bool {
    match op {
        OpCode::MarkRwArgRefContext {
            callee_idx,
            positional: 0,
        } => body.const_sym(*callee_idx) == crate::sym!("make"),
        OpCode::LexImportCall { .. } => body
            .ops
            .get(at + 1)
            .and_then(|next| action_op(body, next, (at + 1, match_param)))
            .is_some_and(|s| matches!(s, SOp::Make { .. })),
        _ => false,
    }
}

/// The `SOp` of the `CallFunc` at `at` when it is a read-only adverb of an
/// associative subscript (`%h{$k}:p`).
// Cost: O(1).
pub(super) fn subscript_adverb_call(body: &CompiledCode, at: usize) -> Option<SOp> {
    match body.ops.get(at)? {
        OpCode::CallFunc {
            name_idx,
            arity: arity @ (5 | 6),
            arg_sources_idx,
            ..
        } if body.const_sym(*name_idx) == crate::symbol::wk::subscript_adverb()
            && super::vm_spec_body_typed::subscript_adverb_read_only(body, at, *arity == 6) =>
        {
            Some(SOp::SubscriptAdverb {
                lexchain: *arity == 6,
                sourced: arg_sources_idx.is_some(),
            })
        }
        _ => None,
    }
}
