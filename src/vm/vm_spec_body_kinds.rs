//! What kind of op each compiled op is (`vm_spec_body`): a pure leaf op,
//! or one that may bail or stop the run.

use super::vm_spec_body::SOp;

/// Every op is a leaf's or a method call: until such a call is really made
/// nothing looks at the body's routine frame (`vm_spec_leaf_call`). An op
/// that can raise an error of its own is left out: the error's backtrace
/// names the routine.
// Cost: O(n), n = ops.
pub(super) fn frame_can_wait(ops: &[SOp]) -> bool {
    ops.iter().all(|op| match op {
        SOp::Call { .. } => true,
        SOp::ValuesChain { .. } => false,
        op => ops_are_leaf(std::slice::from_ref(op)),
    })
}

/// No op runs user code or makes a call: a pure leaf, which a call site may
/// run off its operand stack without preparing a call
/// (`try_method_site_ic_kernel`). Every op is listed, so an op that a later
/// slice adds must decide here.
// Cost: O(n), n = ops.
pub(super) fn ops_are_leaf(ops: &[SOp]) -> bool {
    ops.iter().all(|op| match op {
        SOp::Const(_)
        | SOp::Nil
        | SOp::Bool(_)
        | SOp::Param(_)
        | SOp::ParamCell(_)
        | SOp::Named(_)
        | SOp::CodeParam(_)
        | SOp::SelfValue
        | SOp::Attr(_)
        | SOp::Upvalue(_)
        | SOp::AttrIndex { .. }
        | SOp::Accessor(..)
        | SOp::NoArrayShare
        | SOp::AttrStore(_)
        | SOp::AttrStep { .. }
        | SOp::AttrMeta(..)
        | SOp::ConcatLocal { .. }
        | SOp::MinMax(_)
        | SOp::Join(_)
        | SOp::LocalGet(_)
        | SOp::LocalSet(_)
        | SOp::Decont
        | SOp::DecontResult
        | SOp::SlipCallee(_)
        | SOp::AttrCodeArg { .. }
        | SOp::ClearSource
        | SOp::IntRange { .. }
        | SOp::SlipArg
        | SOp::Nop
        | SOp::Arith(_)
        | SOp::Divide(_)
        | SOp::Negate
        | SOp::StrOf
        | SOp::NumOf
        | SOp::NumCmp(_)
        | SOp::Order(_)
        | SOp::StrCmp(_)
        | SOp::StrCmpRead { .. }
        | SOp::Not
        | SOp::Truthy
        | SOp::Dup
        | SOp::Pop
        | SOp::Nip
        | SOp::ReplaceBelow(_)
        | SOp::DecontBelow(_)
        | SOp::JumpIfFalse(_)
        | SOp::JumpIfTrue(_)
        | SOp::JumpIfDefined(_)
        | SOp::Jump(_)
        | SOp::LocalStep(..)
        | SOp::Destructure { .. }
        | SOp::ItemOf
        | SOp::RealArray(_)
        | SOp::CommaList(_)
        | SOp::VarCell { .. }
        | SOp::AttrCell(_)
        | SOp::Ret
        | SOp::PosArg
        | SOp::Sink
        | SOp::RoCell(_)
        | SOp::NoRwBind(_)
        | SOp::NoAttrRw
        | SOp::NoSlip
        | SOp::BareWord(_)
        | SOp::HashVar(_)
        | SOp::Defined
        | SOp::Capture(_)
        | SOp::Made
        | SOp::MatchValue(_)
        | SOp::Index
        | SOp::IndexKey
        | SOp::SubscriptAdverb { .. }
        | SOp::IndexArgKey(_)
        | SOp::VarTarget
        | SOp::ExistsKey(_)
        | SOp::TypeCheck { .. }
        | SOp::TypeMatch { .. }
        | SOp::AttrElems(_)
        | SOp::NumMethod(_)
        | SOp::LocalMeta(..)
        | SOp::ArrayDecl { .. }
        | SOp::ArrayRefill { .. }
        | SOp::MapDecl { .. }
        | SOp::MapValue { .. }
        | SOp::KeyUpvalue { .. }
        | SOp::IndexUpvalue { .. }
        | SOp::Unscalar
        | SOp::MatchNums { .. }
        | SOp::MatchTruth { .. }
        | SOp::MatchKeep { .. }
        | SOp::MatchCapture(..)
        | SOp::MatchNamed(..)
        | SOp::LitMatch(..)
        | SOp::NamedPair
        | SOp::MakeHash(_)
        | SOp::FromEnd { .. }
        | SOp::NoOpImport { .. }
        | SOp::PairOf { .. }
        | SOp::HashDecl(_)
        | SOp::ValuesChain { .. }
        | SOp::TempSet(_)
        | SOp::ListPair { .. }
        | SOp::HashDeclList { .. }
        | SOp::IndexArgCode(_)
        | SOp::CodeArgPlain(_)
        | SOp::HashStore(_)
        | SOp::OwnElemStep { .. }
        | SOp::OwnDelete(_)
            | SOp::TopicCell(_)
        | SOp::CArrayNew { .. }
        | SOp::TermType(_)
        | SOp::KeywordTerm(_)
        | SOp::CArrayNewOf
        | SOp::PlainList
        | SOp::SeedSet { .. }
        | SOp::SlipRefill(_)
        | SOp::Reduce { .. }
        | SOp::HyperScalar(_)
        | SOp::WhichJoin(_)
        | SOp::SlipList
        | SOp::Concat
        | SOp::ElemOf
        | SOp::ListRepeat { .. }
        | SOp::OwnPush { .. }
        | SOp::OwnElemStore(_)
        | SOp::MetaSeed(_)
        | SOp::ImportWord { .. }
        | SOp::IndexRecv(_)
        | SOp::IndexCells
        | SOp::Slice { .. }
        | SOp::Itemize
        | SOp::CallPure { .. }
        | SOp::ValueArg(_)
        | SOp::ListElem
        | SOp::SpanSlip { .. }
        | SOp::BeginValue(_)
        | SOp::Deopt => true,
        // The routine's frame selects the bindings it reads.
        SOp::Free(_)
        | SOp::FreePush(_)
        | SOp::FreeHashStore(_)
        | SOp::Call { .. }
        | SOp::CallValue { .. }
        | SOp::CallSpread(_)
        | SOp::CallSub { .. }
        | SOp::CallImport { .. }
        | SOp::WhileStart(_)
        | SOp::WhileTest(_)
        | SOp::CallAttrCode { .. }
        // Their errors name the routine.
        | SOp::Try(_)
        | SOp::Fatalize { .. }
        | SOp::New { .. }
        | SOp::Make { .. }
        | SOp::AttrPush(_)
        | SOp::AttrPushValue(_)
        | SOp::AttrTake(..)
        | SOp::AttrClear(_)
        | SOp::AttrHashAssign(_)
        | SOp::AttrArrayAssign(_)
        | SOp::AccessorElemStore { .. }
        | SOp::HashRowStore(_)
        | SOp::ChainStore { .. }
        | SOp::AttrElemStore(_)
        | SOp::AttrHashStore(_)
        | SOp::AttrElemStep { .. }
        | SOp::AttrDelete(_)
        | SOp::CArrayStore(_)
        | SOp::AggAccessor(..)
        // A leaf body runs where no frame continues it mid-loop.
        | SOp::ForStart { .. }
        | SOp::ForNext { .. }
        | SOp::ForLast(_) => false,
    })
}

/// An op that may bail or stop the run: a guard (ADR-22739 D3).
// Cost: O(1).
pub(super) fn is_guard(s: SOp) -> bool {
    matches!(
        s,
        SOp::Attr(_)
            | SOp::Upvalue(_)
            | SOp::Free(_)
            | SOp::AttrIndex { .. }
            | SOp::Named(_)
            | SOp::CodeParam(_)
            | SOp::Accessor(..)
            | SOp::NoArrayShare
            | SOp::Arith(_)
            | SOp::Divide(_)
            | SOp::Negate
            | SOp::StrOf
            | SOp::NumOf
            | SOp::NumCmp(_)
            | SOp::Order(_)
            | SOp::StrCmp(_)
            | SOp::StrCmpRead { .. }
            | SOp::Not
            | SOp::Truthy
            | SOp::JumpIfFalse(_)
            | SOp::JumpIfTrue(_)
            | SOp::JumpIfDefined(_)
            | SOp::LocalStep(..)
            | SOp::Destructure { .. }
            | SOp::ItemOf
            | SOp::RealArray(_)
            | SOp::CommaList(_)
            | SOp::VarCell { .. }
            | SOp::AttrCell(_)
            | SOp::FreePush(_)
            | SOp::FreeHashStore(_)
            | SOp::Call { .. }
            | SOp::CallValue { .. }
            | SOp::CallSub { .. }
            | SOp::CallImport { .. }
            | SOp::CallPure { .. }
            | SOp::ValueArg(_)
            | SOp::WhileStart(_)
            | SOp::WhileTest(_)
            | SOp::CallAttrCode { .. }
            | SOp::SlipCallee(_)
            | SOp::AttrCodeArg { .. }
            | SOp::ClearSource
            | SOp::IntRange { .. }
            | SOp::SlipArg
            | SOp::Try(_)
            | SOp::Fatalize { .. }
            | SOp::New { .. }
            | SOp::PosArg
            | SOp::Sink
            | SOp::RoCell(_)
            | SOp::NoRwBind(_)
            | SOp::NoAttrRw
            | SOp::NoSlip
            | SOp::BareWord(_)
            | SOp::HashVar(_)
            | SOp::Defined
            | SOp::Capture(_)
            | SOp::Made
            | SOp::MatchValue(_)
            | SOp::Index
            | SOp::IndexKey
            | SOp::SubscriptAdverb { .. }
            | SOp::AggAccessor(..)
            | SOp::IndexArgKey(_)
            | SOp::VarTarget
            | SOp::ExistsKey(_)
            | SOp::Make { .. }
            | SOp::TypeCheck { .. }
            | SOp::TypeMatch { .. }
            | SOp::AttrElems(_)
            | SOp::NumMethod(_)
            | SOp::LocalMeta(..)
            | SOp::Deopt
            | SOp::AttrPush(_)
            | SOp::AttrPushValue(_)
            | SOp::AttrTake(..)
            | SOp::AttrClear(_)
            | SOp::AttrHashAssign(_)
            | SOp::AttrArrayAssign(_)
            | SOp::ArrayDecl { .. }
            | SOp::ArrayRefill { .. }
            | SOp::MapDecl { .. }
            | SOp::MapValue { .. }
            | SOp::KeyUpvalue { .. }
            | SOp::IndexUpvalue { .. }
            | SOp::MatchNums { .. }
            | SOp::MatchTruth { .. }
            | SOp::MatchKeep { .. }
            | SOp::MatchCapture(..)
            | SOp::MatchNamed(..)
            | SOp::LitMatch(..)
            | SOp::NamedPair
            | SOp::MakeHash(_)
            | SOp::FromEnd { .. }
            | SOp::NoOpImport { .. }
            | SOp::PairOf { .. }
            | SOp::HashDecl(_)
            | SOp::ValuesChain { .. }
            | SOp::TempSet(_)
            | SOp::ListPair { .. }
            | SOp::HashDeclList { .. }
            | SOp::IndexArgCode(_)
            | SOp::CodeArgPlain(_)
            | SOp::HashStore(_)
            | SOp::OwnElemStep { .. }
            | SOp::OwnDelete(_)
            | SOp::TopicCell(_)
            | SOp::CArrayNew { .. }
            | SOp::TermType(_)
            | SOp::KeywordTerm(_)
            | SOp::CArrayNewOf
            | SOp::CArrayStore(_)
            | SOp::PlainList
            | SOp::SeedSet { .. }
            | SOp::ImportWord { .. }
            | SOp::IndexRecv(_)
            | SOp::IndexCells
            | SOp::Slice { .. }
            | SOp::SlipRefill(_)
            | SOp::Reduce { .. }
            | SOp::HyperScalar(_)
            | SOp::WhichJoin(_)
            | SOp::SlipList
            | SOp::Concat
            | SOp::ElemOf
            | SOp::AttrStep { .. }
            | SOp::AttrMeta(..)
            | SOp::ConcatLocal { .. }
            | SOp::MinMax(_)
            | SOp::Join(_)
            | SOp::ListRepeat { .. }
            | SOp::OwnPush { .. }
            | SOp::OwnElemStore(_)
            | SOp::MetaSeed(_)
            | SOp::HashRowStore(_)
            | SOp::ChainStore { .. }
            | SOp::AttrElemStore(_)
            | SOp::AttrHashStore(_)
            | SOp::AttrElemStep { .. }
            | SOp::AttrDelete(_)
            | SOp::ListElem
            | SOp::SpanSlip { .. }
            | SOp::BeginValue(_)
            | SOp::CallSpread(_)
    )
}
