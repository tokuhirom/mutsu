//! Tier A opcode support tables (ADR-0004 §2.3): which opcodes the JIT can
//! translate, and through which shim. Split out of `vm_jit_compile.rs` purely
//! by size; the acceptance rules are unchanged — a chunk containing any
//! opcode outside these tables (and the explicit arms in `compile_chunk_in`)
//! bails out and stays on the interpreter forever.

use super::vm_jit_helpers as helpers;
use super::*;

/// Payload-free fallible opcodes with a dedicated `(interp) -> status` shim
/// (the hot arith / compare / string family). Returns the shim
/// address for emission, `None` when the opcode is not in this family.
pub(super) fn noarg_shim(op: &OpCode) -> Option<usize> {
    let f: unsafe extern "C" fn(*mut Interpreter) -> u32 = match op {
        OpCode::Add => helpers::add,
        OpCode::Sub => helpers::sub,
        OpCode::Mul => helpers::mul,
        OpCode::Div => helpers::div,
        OpCode::Pow => helpers::pow,
        OpCode::Negate => helpers::negate,
        OpCode::NumLt => helpers::num_lt,
        OpCode::NumLe => helpers::num_le,
        OpCode::NumGt => helpers::num_gt,
        OpCode::NumGe => helpers::num_ge,
        OpCode::NumEq => helpers::num_eq,
        OpCode::NumNe => helpers::num_ne,
        OpCode::Concat => helpers::concat,
        OpCode::StrEq => helpers::str_eq,
        OpCode::StrNe => helpers::str_ne,
        OpCode::StrLt => helpers::str_lt,
        OpCode::StrGt => helpers::str_gt,
        OpCode::StrLe => helpers::str_le,
        OpCode::StrGe => helpers::str_ge,
        OpCode::BitAnd => helpers::bit_and,
        OpCode::BitOr => helpers::bit_or,
        OpCode::BitXor => helpers::bit_xor,
        OpCode::BitShiftLeft => helpers::bit_shift_left,
        OpCode::BitShiftRight => helpers::bit_shift_right,
        OpCode::IntBitNeg => helpers::int_bit_neg,
        _ => return None,
    };
    Some(f as *const () as usize)
}

/// `Mod` / `IntDiv` / `IntMod`, which run through `helpers::division`.
pub(super) fn is_division(op: &OpCode) -> bool {
    matches!(op, OpCode::Mod | OpCode::IntDiv | OpCode::IntMod)
}

/// Straight-line opcodes without a dedicated shim, executed through the
/// generic `helpers::step` (one interpreter dispatch per opcode). Every entry
/// is verified against its `exec_one` arm to unconditionally leave
/// `ip == start + 1` on Ok — no jumps, no compound-loop bodies, no arms that
/// consult or rewrite `ip` beyond the increment. Anything not provably
/// straight-line stays OFF this list and bails the chunk out.
pub(super) fn step_supported(op: &OpCode) -> bool {
    matches!(
        op,
        // Constants / stack shape
        OpCode::LoadNil
            // A catching ladder (ADR-22515 D4) resumes in the interpreter loop.
            | OpCode::GivenEnter { catch: None, .. }
            | OpCode::GivenLeave
            // ADR-22515 D3: a ladder clause's test pushes a Bool and advances.
            | OpCode::WhenTest { .. }
            | OpCode::LoadTrue
            | OpCode::LoadFalse
            | OpCode::Dup
            | OpCode::ReplaceBelow(_)
            | OpCode::ReverseTop(_)
            | OpCode::DecontBelow(_)
            | OpCode::Pop
            | OpCode::ListAssignRhs
            | OpCode::ListAssignStep(..)
            | OpCode::MarkPromiseSink
            // Variable reads
            | OpCode::GetGlobal(..)
            | OpCode::GetOurVar(_)
            | OpCode::GetArrayVar(_)
            | OpCode::GetHashVar(_)
            | OpCode::GetBareWord(..)
            // The same read of a name a `$`-variable shares, a nested sub's
            // declaration, the container test and attribute resolution of an
            // `is rw` accessor's result, a hyper method call and a `Z`/`X`:
            // each arm only advances `ip` by one. Unlisted, one of them kept
            // the whole of a long method body interpreted (#23855).
            | OpCode::GetBareWordOverScalar(..)
            | OpCode::RegisterDecl(_)
            | OpCode::LocalHoldsContainer(_)
            // It only looks at the next op's subscript kind.
            | OpCode::GetLocalDeferred(_)
            | OpCode::LocalHasElementContainers(_)
            | OpCode::StepNestedElement { .. }
            | OpCode::ResolveAttrRwCandidate(_)
            | OpCode::HyperMethodCall { .. }
            | OpCode::MetaOp { .. }
            | OpCode::CallOnValue { .. }
            | OpCode::CallDefined
            | OpCode::LoadRegexClosure { .. }
            | OpCode::Subst { .. }
            | OpCode::StrictEq
            // `=:=` and `nqp::eqaddr`: each arm compares, pushes a Bool and
            // advances `ip` by one. Unlisted, a search loop that tests
            // `nqp::eqaddr(cmp(...), Order::Less)` ran interpreted (#15786).
            | OpCode::ContainerEq(_)
            | OpCode::ContainerEqNamed { .. }
            | OpCode::ContainerEqDeconted { .. }
            | OpCode::InfixFunc { .. }
            | OpCode::MakeRange
            | OpCode::ArrayElementCells(_)
            | OpCode::CaptureSlipCells
            | OpCode::CallMethodDynamic { .. }
            | OpCode::CallMethodDynamicMut { .. }
            | OpCode::MakeListSlip(_)
            | OpCode::MakeSlip
            | OpCode::MakeCapture { .. }
            | OpCode::SlipArgCells(_)
            | OpCode::RestoreForParam
            // `True`/`False`/`Nil`/... in a compunit that imported through a
            // `sub EXPORT` hook (#9047): the folded constant unless the hook
            // installed the name. Its arm only advances `ip` by one. Unlisted,
            // every routine in a module with such a `use` that names `False`
            // ran interpreted (#18211).
            | OpCode::GetShadowableTerm { .. }
            | OpCode::GetTypeCapture(_)
            | OpCode::VarHasContainer(_)
            | OpCode::IsSlip
            | OpCode::GetCaptureVar(..)
            | OpCode::GetCodeVar(_)
            | OpCode::GetCodeVarLocal { .. }
            | OpCode::GetSelfOrNoSelf(_)
            | OpCode::GetUpvalue { .. }
            // `GetUpvalue` fused with the `Index` reading it (ADR-18637):
            // straight-line like both halves. Unlisted, a `start` block reading
            // a captured array in a loop (`@alias[$i +& 255]`) ran interpreted.
            | OpCode::IndexUpvalue { .. }
            | OpCode::KeyUpvalue { .. }
            | OpCode::KeyUpvalueAt { .. }
            | OpCode::GetLexFree { .. }
            // The same reads for a subscript that vivifies its variable:
            // straight-line as well, and as common (`g($h<a>)` of a captured
            // `$h`).
            | OpCode::GetGlobalDeferred(..)
            | OpCode::GetUpvalueDeferred { .. }
            | OpCode::GetLexFreeDeferred { .. }
            // Variable writes / declarations
            | OpCode::SetGlobal(..)
            | OpCode::SetUpvalue { .. }
            | OpCode::SetGlobalRaw { .. }
            | OpCode::SetCallTemp(_)
            | OpCode::GetCallTempRaw(_)
            | OpCode::SetVarDynamic { .. }
            | OpCode::SetVarType { .. }
            | OpCode::SetVarTypeScoped { .. }
            | OpCode::SetVarTypeHoisted { .. }
            | OpCode::AssignExpr(..)
            // `($local = expr)`: the slot form of `AssignExpr`, whose arm
            // stores, publishes a `state` slot and steps -- the same work
            // `helpers::set_local` does for the statement-form `SetLocal`.
            // Unlisted, every routine with an expression assignment (each
            // `nqp::while` counter update) stayed on the interpreter.
            | OpCode::AssignExprLocal(_)
            | OpCode::TopicDotAssign(_)
            | OpCode::AtomicCompoundVar { .. }
            | OpCode::IndexAssignExprNamed { .. }
            | OpCode::IndexAssignLocal { .. }
            | OpCode::WrapVarRef { .. }
            // A fused statement-level `$t := $u` (ADR-9291 D3): rebinds one
            // slot to another's cell and advances `ip` by one, straight-line
            // like the six ops it replaces. Unlisted, every loop holding a
            // rebind left the JIT range at each iteration.
            | OpCode::BindLocalScalar { .. }
            | OpCode::BindLocalAggregate { .. }
            | OpCode::BindLocalValue { .. }
            | OpCode::LetSave { .. }
            | OpCode::LetSaveElem { .. }
            | OpCode::LetSaveElemVivified { .. }
            | OpCode::MarkSigillessBind { .. }
            | OpCode::SetTermMark { .. }
            | OpCode::MarkSigillessBindSource
            | OpCode::MarkVarReadonly(..)
            | OpCode::CheckDynamicVarDeclared(_)
            // A declaration's type check. Straight-line like the
            // `SetVarType*` registration before it: its `exec_one` arm only
            // ever advances `ip` by one, and a subset `where` it runs is
            // re-entrant like a call. Without it every loop body holding a
            // typed `my` ran interpreted (#11467).
            | OpCode::TypeCheck(..)
            | OpCode::TypeCheckBind(..)
            | OpCode::TypeCheckParam(..)
            // A fused local-against-literal `eq`/`ne` (ADR-18357): reads its
            // slot and pushes a Bool, straight-line like the `GetLocal;
            // LoadConst; StrEq` it replaces.
            | OpCode::StrEqLocalConst { .. }
            | OpCode::StrCmpLocals { .. }
            // Increment / decrement
            | OpCode::PostIncrement(..)
            | OpCode::PostDecrement(..)
            | OpCode::PreIncrement(..)
            | OpCode::PreDecrement(..)
            | OpCode::PreIncrementIndex(..)
            | OpCode::PreDecrementIndex(..)
            // Arith predicates
            | OpCode::DivisibleBy
            | OpCode::NotDivisibleBy
            // Closure construction
            | OpCode::MakeLambda(..)
            | OpCode::MakeAnonSub(..)
            | OpCode::MakeAnonSubParams(..)
            | OpCode::MakeGather(..)
            | OpCode::NormalizeReturnSlip
            // A plain parameter returned as the routine's value (#17094): a
            // pure stack op whose arm only advances `ip` by one.
            | OpCode::ReadonlyParamCell
            | OpCode::ReadonlyParamLocal(_)
            // Calls through a code variable (re-entrant, like CallMethod)
            | OpCode::CallOnCodeVar { .. }
            // An `nqp::` value op. Re-entrant like a call (an op can reach an
            // `AT-KEY` override), straight-line like one: its `exec_one` arm
            // only ever advances `ip` by one. It has to be here rather than
            // bail the chunk out, because `CallFunc` — what these ops were
            // before they had an opcode — is JIT-supported, and an nqp-heavy
            // loop is exactly the kind of chunk the JIT is for.
            | OpCode::NqpOp { .. }
            | OpCode::NqpAttrC(..)
            | OpCode::NqpCreateC(..)
            | OpCode::NqpIsTypeC(..)
            // A MOP macro (ADR-22082). Re-entrant (`.WHAT` of a Proxy runs
            // its FETCH) and straight-line, like a method call.
            | OpCode::MopMacro(_)
            // In-place container mutation
            | OpCode::ArrayPush { .. }
            | OpCode::TagContainerRef(..)
            | OpCode::TagContainerRefReversed(..)
            | OpCode::ClearContainerRefTag
            | OpCode::MarkAccessorRefContext
            | OpCode::MarkValuesReadContext
            | OpCode::MarkLvalueInvocantRefContext(..)
            | OpCode::AttrContainerRef(..)
            | OpCode::PublicRwAttrContainerRef(..)
            | OpCode::ForAccessorItem(..)
            | OpCode::BindsWithoutScalar(..)
            | OpCode::MarkRwArgRefContext { .. }
            | OpCode::MarkRwArgRefContextCallee(..)
            // Not `EvalSite`: it runs the call after it too, and the step
            // shims would run that call a second time.
            // List / hash construction, indexing and coercion
            | OpCode::MakeArray(_)
            | OpCode::MakeArrayOfRefs(_)
            | OpCode::MakeRealArray(_)
            | OpCode::MakeRealArrayNoFlatten(_)
            | OpCode::MakeRealArrayOfVar { .. }
            | OpCode::MakeHash(_)
            | OpCode::MakePair
            | OpCode::MakeNamedArg { .. }
            | OpCode::CheckCodeVarValue { .. }
            | OpCode::CoerceToList
            | OpCode::SeqToList
            | OpCode::ListToSeq
            | OpCode::Itemize
            | OpCode::ItemizeArg
            | OpCode::IndexBindValue
            | OpCode::DeitemizeZen
            | OpCode::Decont
            | OpCode::DerefContainer
            | OpCode::ElementReplaced
            | OpCode::DerefResult
            | OpCode::DecontListElems
            | OpCode::Index { .. }
            | OpCode::TypeNameSubscript { .. }
            | OpCode::IsShapedArray
            | OpCode::IndexVarRef { .. }
            | OpCode::IndexInvocantRef { .. }
            | OpCode::IndexArgRef(..)
            | OpCode::RwArgCalleeBindsContainer(..)
            | OpCode::IndexAutovivifyLazy { .. }
            // The terminal subscript of a bind source (`my $t := %h<a>`),
            // whose arm is the same straight-line call. Unlisted, every loop
            // body binding an element ran interpreted (#17874).
            | OpCode::IndexAutovivifyLazyTerminal { .. }
            // `%h{$k}++` / `@a[$i]--`: straight-line like the prefix forms
            // listed above (the lean `%` step, else the generic increment,
            // which may run a user `.succ` and raise like any other step).
            // Unlisted, every loop counting into a hash
            // (`for @words -> $w { %c{$w}++ }`) ran interpreted.
            | OpCode::PostIncrementIndex(..)
            | OpCode::PostDecrementIndex(..)
            // String / bool / numeric helpers
            | OpCode::StringConcat(_)
            | OpCode::StrCoerce
            | OpCode::BoolCoerce
            | OpCode::Not
            | OpCode::NotThreaded
            | OpCode::Gcd
            | OpCode::Lcm
            | OpCode::NumCoerce
            // METAOP_ASSIGN identity seed -- straight-line; throws only for the
            // `/=` / `%=` no-zero-argument case, which propagates like any other
            // fallible step shim. Must stay listed: it sits in every `$i += 1`.
            | OpCode::MetaAssignIdentity(_)
            | OpCode::GetLocalMetaAssign { .. }
            // Sink context (forces lazies / throws unhandled Failures)
            | OpCode::SinkPop(_, _)
            | OpCode::SinkPopCall(_)
            | OpCode::SinkPopKeepProxy(_, _)
            // An assignment statement's sink: straight-line like `SinkPop`
            // (its arm drains a lazy value or raises a fatal Failure, then
            // steps). Unlisted, every loop body holding an element store
            // (`@a[$i] = $v;`) was rejected whole and ran interpreted (#19285).
            | OpCode::SinkPopAssign
            // Topic / context markers
            | OpCode::MarkBindContext
            // `my $x := ...`'s scalar-bind marker, the sibling of
            // `MarkBindContext`: sets one flag and steps.
            | OpCode::MarkScalarBindContext
            // A statement-level `$x := ...`'s rebind marker: sets one flag
            // and steps, like the scalar-bind marker beside it. Unlisted,
            // every loop holding a value rebind ran interpreted (ADR-9291 K0).
            | OpCode::MarkRebindContext { .. }
            | OpCode::MarkVarDeclContext
            // A sigilless or `constant` declaration's marker (`my \y = $i`):
            // sets one flag and steps. Unlisted, every loop holding such a
            // declaration ran interpreted (#22399).
            | OpCode::MarkConstantContext
            | OpCode::MarkExplicitInitializerContext
            | OpCode::MarkShapedDeclContext
            | OpCode::StashVarDeclInit { .. }
            | OpCode::SetTopic
            | OpCode::GetGivenPointyTopic { .. }
            | OpCode::SaveTopic
            | OpCode::RestoreTopic
            | OpCode::EnterPointyTopic
            | OpCode::ExitPointyTopic
            | OpCode::PushEnterResult
            | OpCode::LoadEnterResult
            // `state` variable one-time initialization store, guarded by
            // `StateVarInitGuard` (see the explicit arm in
            // `vm_jit_compile.rs::compile_range`/`build`). Infallible,
            // straight-line -- never touches `ip` beyond the `+= 1` its own
            // `exec_one` arm does.
            | OpCode::StateVarInit(..)
            // Always-throwing terminator (records its own resume point)
            | OpCode::Die { .. }
            // A call result's Failure check under a fatal scope: straight-line,
            // fallible only by throwing.
            | OpCode::FatalizeCallResult
            // A native-int `+`/`-`/`*` (`my int $a = $b + $c`): fallible only
            // on a non-Int operand, straight-line (`ip += 1`). Rejecting it
            // left every typed-native loop body on the interpreter (#12151).
            | OpCode::NativeIntArithmetic { .. }
            // Loop control. Both only ever raise the control signal (no `Ok`
            // path at all), which `step` parks like any other error, so the
            // loop that owns the body receives exactly what the interpreter
            // would have returned. Without them a `last if ...` body stayed on
            // the interpreter.
            | OpCode::Last(_)
            | OpCode::Next(_)
    )
}
