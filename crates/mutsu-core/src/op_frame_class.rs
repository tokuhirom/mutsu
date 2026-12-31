//! The frame needs of each op (ADR-22636 D1): which class of frame state an
//! op can touch, decided by a `match` with no wildcard arm, so a new op does
//! not compile until it is classified here.
//!
//! The direct frame (ADR-22636, a slot frame with a wider admission) admits a
//! body by these classes; the per-slot and per-plan facts a class leaves open
//! (is this slot a parameter, is this name frame-owned) are the admission's
//! (`vm_method_slot_frame`). A class here is an upper bound: an op in an
//! admitted class may still be refused by those facts, and an op in a refused
//! class is never admitted.

use crate::opcode::OpCode;

/// See the module docs. Ordered roughly from "touches nothing" to "touches
/// the frame's name-keyed state".
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FrameOpClass {
    /// Reads and writes no name and no slot: constants, arithmetic, comparisons, truth tests, forward jumps, stack shuffles, `Itemize`/`DerefContainer`, `ContainerizePair`, `Return`.
    Pure,
    /// Reads a local slot (`GetLocal`); the admission asks whether the slot's read is plain.
    LocalRead,
    /// Writes or updates a local slot; a parameter slot makes it a parameter write (refused).
    LocalWrite,
    /// A method call: on a stack value (`CallMethod`) or on a slot or name (`CallMethodMut`); the admission checks the receiver and the arguments.
    MethodCall,
    /// Reads a variable, a type word or a routine by name.
    NameRead,
    /// Declares a variable (`my`, `our`, `state`) or its type.
    Decl,
    /// Writes or binds a name outside the frame's slots.
    NameWrite,
    /// Creates a closure or a cell a closure shares.
    Closure,
    /// Reads or writes `$_`, `$/` or `$!`.
    RoutineState,
    /// Dispatch over a capture or a code value: `callsame` and friends, `|c`, a call on a value.
    Dispatch,
    /// Looks names up at run time or changes the lexical scope: `::()`, `MY::`, `CALLER::`, imports, pragmas.
    Reflective,
    /// A phaser, `let` or `temp`.
    Phaser,
    /// Not admitted to a direct frame yet: loops, aggregates, subscripts, I/O, package declarations and the other ops no direct body has needed so far.
    Unsupported,
}

impl OpCode {
    /// This op's [`FrameOpClass`].
    // Cost: O(1).
    pub fn frame_class(&self) -> FrameOpClass {
        match self {
            OpCode::LoadConst(..)
            | OpCode::ReadonlyParamCell
            | OpCode::ReadonlyParamCellTyped(..)
            | OpCode::LoadNil
            | OpCode::LoadTrue
            | OpCode::LoadFalse
            | OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::Div
            | OpCode::Mod
            | OpCode::Pow
            | OpCode::Negate
            | OpCode::DerefContainer
            | OpCode::ElementReplaced
            | OpCode::DerefResult
            | OpCode::Itemize
            | OpCode::ItemizeArg
            | OpCode::ItemArgContainer(..)
            | OpCode::ItemContainer(..)
            | OpCode::ItemizeContainer
            | OpCode::Not
            | OpCode::IsSlip
            | OpCode::Concat
            | OpCode::NumEq
            | OpCode::NumNe
            | OpCode::NumLt
            | OpCode::NumLe
            | OpCode::NumGt
            | OpCode::NumGe
            | OpCode::StrEq
            | OpCode::StrNe
            | OpCode::IntDiv
            | OpCode::ContainerizePair
            | OpCode::Jump(..)
            | OpCode::JumpIfFalse(..)
            | OpCode::JumpIfTrue(..)
            | OpCode::Dup
            | OpCode::ReplaceBelow(..)
            | OpCode::ReverseTop(..)
            | OpCode::DecontBelow(..)
            | OpCode::Pop
            | OpCode::Return => FrameOpClass::Pure,
            OpCode::GetLocal(..) | OpCode::ReadonlyParamLocal(..) => FrameOpClass::LocalRead,
            OpCode::GetLocalMetaAssign { .. }
            | OpCode::ConcatAssignLocal(..)
            | OpCode::SetLocalRaw(..)
            | OpCode::SetLocal(..)
            | OpCode::SetCallTemp(..)
            | OpCode::MetaAssignIdentity(..)
            | OpCode::PreIncrement(..)
            | OpCode::PreDecrement(..)
            | OpCode::PostIncrement(..)
            | OpCode::PostDecrement(..)
            | OpCode::IndexAssignLocal { .. }
            | OpCode::AssignExprLocal(..) => FrameOpClass::LocalWrite,
            OpCode::CallMethod { .. } | OpCode::CallMethodMut { .. } => FrameOpClass::MethodCall,
            OpCode::GetLocalDeferred(..)
            | OpCode::GetGlobalDeferred(..)
            | OpCode::GetGlobal(..)
            | OpCode::GetUpvalue { .. }
            | OpCode::GetUpvalueDeferred { .. }
            | OpCode::GetLexFree { .. }
            | OpCode::GetLexFreeDeferred { .. }
            | OpCode::GetSelfOrNoSelf(..)
            | OpCode::CheckDynamicVarDeclared(..)
            | OpCode::GetOurVar(..)
            | OpCode::GetArrayVar(..)
            | OpCode::GetHashVar(..)
            | OpCode::GetBareWord(..)
            | OpCode::GetTypeCapture(..)
            | OpCode::VarHasContainer(..)
            | OpCode::GetBareWordOverScalar(..)
            | OpCode::GetShadowableTerm { .. }
            | OpCode::GetExportTermOrJump { .. }
            | OpCode::GetCaptureVar(..)
            | OpCode::GetCodeVar(..)
            | OpCode::GetCodeVarLocal { .. }
            | OpCode::GetEnvIndex(..)
            | OpCode::ExistsEnvIndex(..)
            | OpCode::GetImportedVar { .. }
            | OpCode::PushScalarBesideType(..)
            | OpCode::PopScalarBesideType { .. }
            | OpCode::GetHookExport { .. }
            | OpCode::GetOuterVar { .. }
            | OpCode::GetOuterCapture { .. } => FrameOpClass::NameRead,
            OpCode::SetLocalDecl { .. }
            | OpCode::DeclareOurScalar { .. }
            | OpCode::RedeclareOurContainer { .. }
            | OpCode::MarkConstantContext
            | OpCode::MarkExplicitInitializerContext
            | OpCode::MarkVarDeclContext
            | OpCode::MarkShapedDeclContext
            | OpCode::StashVarDeclInit { .. }
            | OpCode::SetVarType { .. }
            | OpCode::SetVarTypeScoped { .. }
            | OpCode::SetVarTypeHoisted { .. }
            | OpCode::ResetStateLocals { .. }
            | OpCode::StateVarInit(..)
            | OpCode::StateVarInitGuard(..)
            | OpCode::SetVarDynamic { .. } => FrameOpClass::Decl,
            OpCode::SetUpvalue { .. }
            | OpCode::SetGlobal(..)
            | OpCode::SetGlobalRaw { .. }
            | OpCode::IndexAssignExprNamed { .. }
            | OpCode::IndexAssignPseudoStashNamed { .. }
            | OpCode::IndexAssignPseudoStashKeyed { .. }
            | OpCode::AtomicCompoundVar { .. }
            | OpCode::PublishOuterVar { .. }
            | OpCode::RegisterVarExport { .. }
            | OpCode::PublishExportStashVar { .. }
            | OpCode::PublishHidingConstant { .. }
            | OpCode::BindPackageConstant { .. }
            | OpCode::ShareLazyArrayInit { .. }
            | OpCode::SetCallerVar { .. }
            | OpCode::CallerVarCell { .. }
            | OpCode::SymbolicDerefStore(..)
            | OpCode::IndirectTypeLookupStore
            | OpCode::IndirectSymbolBind(..) => FrameOpClass::NameWrite,
            OpCode::LoadRegexClosure { .. }
            | OpCode::CaptureVarCell
            | OpCode::ListOfVariable { .. }
            | OpCode::MakeGather(..)
            | OpCode::MakeAnonSub(..)
            | OpCode::MakeAnonSubParams(..)
            | OpCode::MakeLambda(..)
            | OpCode::MakeBlockClosure(..)
            | OpCode::CaptureNestedMethodEnv(..)
            | OpCode::BoxOuterRef { .. }
            | OpCode::ShareLaterDecl { .. } => FrameOpClass::Closure,
            OpCode::SetTopic
            | OpCode::GetGivenPointyTopic { .. }
            | OpCode::SaveTopic
            | OpCode::RestoreTopic
            | OpCode::EnterPointyTopic
            | OpCode::ExitPointyTopic
            | OpCode::TopicDotAssign(..)
            | OpCode::RoutineMagic
            | OpCode::BlockMagic
            | OpCode::Subst { .. }
            | OpCode::NonDestructiveSubst { .. }
            | OpCode::Transliterate { .. }
            | OpCode::TakeMatchVar
            | OpCode::TryCatch { .. } => FrameOpClass::RoutineState,
            OpCode::FlattenSlurpy { .. }
            | OpCode::MakeCapture { .. }
            | OpCode::CallMethodDynamic { .. }
            | OpCode::CallMethodDynamicMut { .. }
            | OpCode::AssignCallOnValue
            | OpCode::RunAssignedCall(_)
            | OpCode::CallOnValue { .. }
            | OpCode::CallOnCodeVar { .. }
            | OpCode::HyperMethodCallDynamic { .. } => FrameOpClass::Dispatch,
            OpCode::MopMacro(..)
            | OpCode::GetPseudoStash(..)
            | OpCode::GetPseudoStashKeyed(..)
            | OpCode::CompletePseudoStash(..)
            | OpCode::GetLexicalStash { .. }
            | OpCode::DeclareRequireStub { .. }
            | OpCode::ImportScope { .. }
            | OpCode::RuntimeHasDecl(..)
            | OpCode::UseModule { .. }
            | OpCode::LexImportCall { .. }
            | OpCode::LexImportInfix { .. }
            | OpCode::LexImportMeta { .. }
            | OpCode::LexImportBuiltinOp { .. }
            | OpCode::ImportModule { .. }
            | OpCode::NoModule(..)
            | OpCode::NeedModule(..)
            | OpCode::PreloadModule { .. }
            | OpCode::UseLibPath
            | OpCode::SetPragma(..)
            | OpCode::GetCallerVar { .. }
            | OpCode::GetCallersVar { .. }
            | OpCode::GetCallerOuterVar { .. }
            | OpCode::IndirectTypeLookup { .. }
            | OpCode::IndirectCodeLookup(..)
            | OpCode::SymbolicDeref { .. } => FrameOpClass::Reflective,
            OpCode::CheckPhaser { .. }
            | OpCode::LeaveGuard { .. }
            | OpCode::PushEnterResult
            | OpCode::LoadEnterResult
            | OpCode::LoadOutputResult
            | OpCode::OnceExpr { .. }
            | OpCode::BlockOnceExpr { .. }
            | OpCode::FirstPhaser { .. }
            | OpCode::BeginOnceExpr { .. }
            | OpCode::PhaserEnd { .. }
            | OpCode::CheckPhaserStart { .. }
            | OpCode::CheckPhaserEnd
            | OpCode::EndBeginPrologue
            | OpCode::RunCheckCode
            | OpCode::MainlineStart
            | OpCode::LetSave { .. }
            | OpCode::LetSaveElem { .. }
            | OpCode::LetSaveElemVivified { .. }
            | OpCode::LetBlock { .. } => FrameOpClass::Phaser,
            OpCode::CallTrir { .. }
            | OpCode::PatchRegexAdverbPos
            | OpCode::PatchRegexAdverbContinue
            | OpCode::PatchRegexAdverbNth
            | OpCode::PatchRegexAdverbX
            | OpCode::GetLocalRaw(..)
            | OpCode::KeepLocalCell(..)
            | OpCode::GetScalarContainer { .. }
            | OpCode::WrapPackageVarRef { .. }
            | OpCode::GetCallTempRaw(..)
            | OpCode::CheckCodeVarValue { .. }
            | OpCode::CoerceToList
            | OpCode::SeqToList
            | OpCode::ListToSeq
            | OpCode::RoleGroupToCandidate
            | OpCode::PushLastRegisteredClass
            | OpCode::PushLastRegisteredRole
            | OpCode::NativeIntArithmetic { .. }
            | OpCode::IntBitNeg
            | OpCode::BoolBitNeg
            | OpCode::StrBitNeg
            | OpCode::MakeSlip
            | OpCode::MakeSlipAt(..)
            | OpCode::SlipPositionals
            | OpCode::MakeListSlip(..)
            | OpCode::ArrayElementCells(..)
            | OpCode::CaptureSlipCells
            | OpCode::SlipArgCells(..)
            | OpCode::DeSlip
            | OpCode::UnpackCheck { .. }
            | OpCode::UnpackFits { .. }
            | OpCode::UnpackNamed { .. }
            | OpCode::Decont
            | OpCode::DecontListElems
            | OpCode::DeitemizeForBind
            | OpCode::IndexBindValue
            | OpCode::DeitemizeZen
            | OpCode::ItemizeVar { .. }
            | OpCode::ListInfixItem { .. }
            | OpCode::ForReboundSource { .. }
            | OpCode::WrapScalar
            | OpCode::WrapTypedContainer { .. }
            | OpCode::NotThreaded
            | OpCode::BoolCoerce
            | OpCode::WrapVarRef { .. }
            | OpCode::BindLocalScalar { .. }
            | OpCode::BindLocalAggregate { .. }
            | OpCode::BindLocalValue { .. }
            | OpCode::CaptureRwArgCell
            | OpCode::MarkReadonlyRwTail
            | OpCode::AttrContainerRef(..)
            | OpCode::PublicRwAttrContainerRef(..)
            | OpCode::ForAccessorItem(..)
            | OpCode::BindsWithoutScalar(..)
            | OpCode::AssignedAccessorContainer(..)
            | OpCode::ResolveAttrRwCandidate(..)
            | OpCode::MarkBindContext
            | OpCode::MarkScalarBindContext
            | OpCode::MarkParamRawBindContext
            | OpCode::MarkRebindContext { .. }
            | OpCode::MarkAccessorRefContext
            | OpCode::MarkValuesReadContext
            | OpCode::ConsumeReifiedSeq
            | OpCode::MarkLvalueInvocantRefContext(..)
            | OpCode::MarkRwArgRefContext { .. }
            | OpCode::MarkRwArgRefContextCallee(..)
            | OpCode::EvalSite(_)
            | OpCode::MarkArrayShareSource(..)
            | OpCode::NumNeNative(..)
            | OpCode::ApproxEq
            | OpCode::ContainerEq(..)
            | OpCode::ContainerEqNamed { .. }
            | OpCode::ContainerEqDeconted { .. }
            | OpCode::ContainerEqRaw
            | OpCode::ContainerEqRawAggregate
            | OpCode::StrEqLocalConst { .. }
            | OpCode::StrCmpLocals { .. }
            | OpCode::StrLt
            | OpCode::StrGt
            | OpCode::StrLe
            | OpCode::StrGe
            | OpCode::Before
            | OpCode::After
            | OpCode::Spaceship
            | OpCode::Cmp
            | OpCode::Coll
            | OpCode::Unicmp
            | OpCode::Leg
            | OpCode::StrictEq
            | OpCode::StrictNe
            | OpCode::Eqv
            | OpCode::SmartMatchExpr { .. }
            | OpCode::DivisibleBy
            | OpCode::NotDivisibleBy
            | OpCode::IntMod
            | OpCode::Gcd
            | OpCode::Lcm
            | OpCode::InfixMin { .. }
            | OpCode::InfixMax { .. }
            | OpCode::StringRepeat
            | OpCode::ListRepeat { .. }
            | OpCode::FunctionCompose
            | OpCode::ButMixin { .. }
            | OpCode::Isa
            | OpCode::Does { .. }
            | OpCode::DoesVar { .. }
            | OpCode::JumpIfNotRole(..)
            | OpCode::MakeRoleInit
            | OpCode::MakePair
            | OpCode::MakeNamedArg { .. }
            | OpCode::BitAnd
            | OpCode::BitOr
            | OpCode::BitXor
            | OpCode::BitShiftLeft
            | OpCode::BitShiftRight
            | OpCode::BoolBitOr
            | OpCode::BoolBitAnd
            | OpCode::BoolBitXor
            | OpCode::StrBitAnd
            | OpCode::StrBitOr
            | OpCode::StrBitXor
            | OpCode::StrShiftLeft
            | OpCode::StrShiftRight
            | OpCode::SetElem
            | OpCode::SetCont
            | OpCode::SetUnion(..)
            | OpCode::SetAddition(..)
            | OpCode::SetIntersect(..)
            | OpCode::SetMultiply(..)
            | OpCode::SetDiff(..)
            | OpCode::SetSymDiff(..)
            | OpCode::SetSubset
            | OpCode::SetSuperset
            | OpCode::SetStrictSubset
            | OpCode::SetStrictSuperset
            | OpCode::JunctionAny
            | OpCode::JunctionAll
            | OpCode::JunctionOne
            | OpCode::JunctionAnyN(..)
            | OpCode::JunctionAllN(..)
            | OpCode::JunctionOneN(..)
            | OpCode::Sequence { .. }
            | OpCode::Label(..)
            | OpCode::Goto
            | OpCode::JumpIfNotNil(..)
            | OpCode::CallDefined
            | OpCode::XorXor
            | OpCode::ListAssignRhs
            | OpCode::ListAssignStep(..)
            | OpCode::MarkPromiseSink
            | OpCode::StartPrefix
            | OpCode::SinkPop(..)
            | OpCode::SinkPopCall(..)
            | OpCode::SinkPopKeepProxy(..)
            | OpCode::SinkPopAssign
            | OpCode::WarnSuppressPush
            | OpCode::WarnSuppressPop
            | OpCode::ThrowIfFailure
            | OpCode::MakeRange
            | OpCode::MakeRangeExcl
            | OpCode::MakeRangeExclStart
            | OpCode::MakeRangeExclBoth
            | OpCode::MakeArray(..)
            | OpCode::MakeSplicedList { .. }
            | OpCode::MakeArrayOfRefs(..)
            | OpCode::MakeRealArray(..)
            | OpCode::MakeRealArrayNoFlatten(..)
            | OpCode::MakeRealArrayOfVar { .. }
            | OpCode::MakeHash(..)
            | OpCode::MakeHashFromPairs(..)
            | OpCode::Say(..)
            | OpCode::Put(..)
            | OpCode::Print(..)
            | OpCode::Note(..)
            | OpCode::CallFunc { .. }
            | OpCode::NqpOp { .. }
            | OpCode::NqpAttrC(..)
            | OpCode::NqpCreateC(..)
            | OpCode::NqpIsTypeC(..)
            | OpCode::CallFuncNamed { .. }
            | OpCode::ArrayPush { .. }
            | OpCode::BlockScope { .. }
            | OpCode::BlockLocalScope { .. }
            | OpCode::SucceedBarrier { .. }
            | OpCode::ProtectRegion { .. }
            | OpCode::OwnMatchVar { .. }
            | OpCode::DoBlockExpr { .. }
            | OpCode::DoGivenExpr { .. }
            | OpCode::Eager
            | OpCode::Index { .. }
            | OpCode::IndexUpvalue { .. }
            | OpCode::KeyUpvalue { .. }
            | OpCode::KeyUpvalueAt { .. }
            | OpCode::IsShapedArray
            | OpCode::IndexVarRef { .. }
            | OpCode::TypeNameSubscript { .. }
            | OpCode::IndexInvocantRef { .. }
            | OpCode::IndexArgRef(..)
            | OpCode::RwArgCalleeBindsContainer(..)
            | OpCode::IndexAutovivifyLazy { .. }
            | OpCode::IndexAutovivifyLazyTerminal { .. }
            | OpCode::IndexTailElem { .. }
            | OpCode::DeleteIndexNamed(..)
            | OpCode::DeleteIndexExpr(..)
            | OpCode::MultiDimIndex { .. }
            | OpCode::MultiDimIndexAssign { .. }
            | OpCode::MultiDimIndexAssignNested { .. }
            | OpCode::MultiDimIndexAssignGeneric { .. }
            | OpCode::MultiDimIndexBindRef { .. }
            | OpCode::ForElementSource(..)
            | OpCode::ForBufElements
            | OpCode::HasOwnMethod(..)
            | OpCode::HeldCells(..)
            | OpCode::HyperSlice(..)
            | OpCode::StringConcat(..)
            | OpCode::Last(..)
            | OpCode::Next(..)
            | OpCode::Redo(..)
            | OpCode::LastValue
            | OpCode::NextValue
            | OpCode::LoopControlLabelArg(..)
            | OpCode::Proceed
            | OpCode::Succeed
            | OpCode::ReactDone
            | OpCode::SupplyBodyDone
            | OpCode::TagContainerRef(..)
            | OpCode::TagContainerRefReversed(..)
            | OpCode::ClearContainerRefTag
            | OpCode::TagElementSource { .. }
            | OpCode::TagElementSourcePath { .. }
            | OpCode::ClearElementSource
            | OpCode::ForgetSlot(..)
            | OpCode::UndefineAggregate(..)
            | OpCode::NumCoerce
            | OpCode::StrCoerce
            | OpCode::UptoRange
            | OpCode::PreIncrementIndex(..)
            | OpCode::PreDecrementIndex(..)
            | OpCode::PostIncrementIndex(..)
            | OpCode::PostDecrementIndex(..)
            | OpCode::IndexElemAutoviv { .. }
            | OpCode::AssignExpr(..)
            | OpCode::IndexAssignExprNested { .. }
            | OpCode::IndexAssignDeepNested { .. }
            | OpCode::IndexAssignGeneric { .. }
            | OpCode::AssignReadOnly
            | OpCode::CheckReadOnly(..)
            | OpCode::CheckReadOnlyModify(..)
            | OpCode::SigillessAggregateStore { .. }
            | OpCode::BoundAggregateStore { .. }
            | OpCode::AssignThroughLocal(..)
            | OpCode::LocalHoldsContainer(..)
            | OpCode::LocalHasElementContainers(..)
            | OpCode::StepNestedElement { .. }
            | OpCode::StepThroughLocal { .. }
            | OpCode::MarkSigillessBindSource
            | OpCode::MarkSigillessBind { .. }
            | OpCode::SetTermMark { .. }
            | OpCode::MarkVarReadonly(..)
            | OpCode::WhileLoop { .. }
            | OpCode::ForLoop(..)
            | OpCode::RestoreForParam
            | OpCode::CStyleLoop { .. }
            | OpCode::GivenEnter { .. }
            | OpCode::GivenLeave
            | OpCode::Given { .. }
            | OpCode::WhenTest { .. }
            | OpCode::When { .. }
            | OpCode::Default { .. }
            | OpCode::RepeatLoop { .. }
            | OpCode::ExistsExpr
            | OpCode::ExistsIndexAdv(..)
            | OpCode::ExistsIndexNamedAdv { .. }
            | OpCode::Reduction(..)
            | OpCode::Take
            | OpCode::TakeLoopValue
            | OpCode::PackageScope { .. }
            | OpCode::RegisterPackage { .. }
            | OpCode::ApplyPackageTrait { .. }
            | OpCode::ApplyConstantTrait { .. }
            | OpCode::ClaimTypeTraits { .. }
            | OpCode::SetPackageKind { .. }
            | OpCode::RegisterPackageMy { .. }
            | OpCode::RegisterPackageStub { .. }
            | OpCode::ClearPackageStub { .. }
            | OpCode::SeedPackageBodySlots { .. }
            | OpCode::ShadowedBodySlots { .. }
            | OpCode::BoxCopiedParam(..)
            | OpCode::SetCurrentPackage { .. }
            | OpCode::HyperMethodCall { .. }
            | OpCode::HyperOp { .. }
            | OpCode::HyperFuncOp { .. }
            | OpCode::MetaOp { .. }
            | OpCode::MetaOpAssign { .. }
            | OpCode::AssignTargets { .. }
            | OpCode::AssignThroughTargets(..)
            | OpCode::MetaOpNary { .. }
            | OpCode::InfixFunc { .. }
            | OpCode::FlipFlopExpr { .. }
            | OpCode::RoutineScope { .. }
            | OpCode::LoopExitGuard { .. }
            | OpCode::PushBlockFrame
            | OpCode::PopBlockFrame
            | OpCode::FatalizeCallResult
            | OpCode::NoteSliceIndex(..)
            | OpCode::FatalizeSlice(..)
            | OpCode::Die { .. }
            | OpCode::Fail(..)
            | OpCode::NormalizeReturnSlip
            | OpCode::CheckBlockReturn(..)
            | OpCode::ReturnFromNonRoutine(..)
            | OpCode::RegisterDecl(..)
            | OpCode::ThrowUndeclaredRoutine(..)
            | OpCode::RegisterEnum { .. }
            | OpCode::RegisterEnumShell { .. }
            | OpCode::AugmentClass { .. }
            | OpCode::RegisterSubset { .. }
            | OpCode::ReactScope { .. }
            | OpCode::WheneverScope { .. }
            | OpCode::TypeCheck(..)
            | OpCode::TypeCheckBind(..)
            | OpCode::TypeCheckParam(..)
            | OpCode::Trace(..)
            | OpCode::CoverageHit(..)
            | OpCode::ApplyVarTrait { .. }
            | OpCode::VarTraitCtl { .. } => FrameOpClass::Unsupported,
        }
    }
}
