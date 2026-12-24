//! The precompilation cache's version stamp (moved below the runtime for
//! the core crate split, ADR-22524).

/// The interpreter version stamp embedded in cache files.
/// Cache is invalidated whenever this changes.
/// Includes the crate version, a cache format version that should be bumped
/// whenever the AST enum layout changes (adding/removing/reordering variants),
/// and the running executable's modification time.
///
/// The executable mtime is essential: the cache stores the AST *after* compile-
/// time transforms (the NativeCall `Pointer` / `Rational` prelude injection,
/// roast-directive preprocessing). Those transforms live in
/// the binary, not the source, so a rebuilt mutsu that changes any of them must
/// not reuse a cache produced by an older build. The crate version is a fixed
/// "0.1.0" across every dev build and CACHE_FORMAT_VERSION only tracks enum
/// layout, so neither catches logic changes — which is why a stale post-injection
/// AST could survive the prelude-injection fix and resurface as an undeclared
/// `Pointer`. Stamping the exe mtime invalidates the cache on every rebuild,
/// removing the need to manually `rm` the cache after parser/compiler changes.
pub fn interpreter_version() -> String {
    // Bump CACHE_FORMAT_VERSION when Stmt/Expr/Value enum variants change,
    // or when `CacheMetadata` / `ParseEffects` gain or lose a field.
    // 9: `Value` gained `BufStorage` (ADR-0015 P2), which also shifted the
    // serialized `SerValue` discriminants after `Array`.
    // 10: `BufStorage`'s element descriptor became `ElemKind` (ADR-0015 P3),
    // so its third field serializes as an enum rather than a bool.
    // 11: `Expr::DoBlock` gained `origin: DoBlockOrigin` (GH-7635), so a
    // cached node from an older build deserializes a field short.
    // 12: `SerValue::Instance` gained `sig_info`, so a cached `Signature`
    // literal now carries its structured parameter data instead of an id
    // pointing at a side table the cache cannot reach.
    // 14: `Expr::AnonSub` gained `doc` and `ParseEffects` gained `decl_docs`
    // (declarator docs attached by the parser, ADR-0136).
    // 15: `Expr::Subst`/`NonDestructiveSubst` and `SerValue::RegexWithAdverbs`
    // lost `perl5` (the `:P5` regex adverb is gone, ADR-0138).
    // 16: `SerValue` gained `RegexDeclared` (a grammar token's verbatim
    // declaration text), shifting the discriminants after `Regex`.
    // 21: source spelling records gained semicolon-separated array sections.
    // 22: source spelling records gained labelled blocks and imported terms.
    // 26: `ModuleLoadFacts` gained `routine_enums` (#13010).
    // 27: `CompiledFunction` and `TrChunk` carry hidden-from-backtrace metadata.
    // 28: `Stmt::MarkBoundContainer` is gone (ADR-0097), shifting the `Stmt`
    // discriminants after it.
    // 29: `BindingDesc` lost `deleted_index_sym` (ADR-0097).
    // 30: `BindingDesc` lost `bound_slice_sym` (ADR-0097).
    // 31: `CompiledCode` lost `names_var_method` (ADR-0097).
    // 32: named method calls carry their resolved receiver slot; BindingDesc
    // lost scalar_no_container_sym, replaced by the binding's readonly kind.
    // 33: variable and call-assignment declarations carry anonymous provenance.
    // 34: our scalar declarations carry their own optional constraint.
    // 35: split package runtime bodies carry their own our aliases.
    // 36: package declarations and bytecode retain executable traits.
    // 37: class/role plans distinguish compiler-qualified declaration names.
    // 38: ancestor publication; 39: compiled attribute traits and bracket spelling.
    // 40: Method initializers retain their declaration/prototype identity.
    // 41: Role headers retain the written interleaving of trait families.
    // 42: `ModuleLoadFacts` gained `my_constant_names` (#14330).
    // 43: composition Whatever spelling retains the unexpanded source operand.
    // 44: static regex named captures distinguish hash aliases.
    // 45: interpolating word quotes retain their source delimiter.
    // 46: compile inputs record the scan behind a `use`'s block bindings.
    // 54: `Stmt::SetLine` carries the statement's source range (ADR-10723 §4).
    // 55: `OpCode::IndexAssignLocal` split from `IndexAssignExprNamed`, which
    // lost `target_slot` (ADR-14632 §2.5).
    // 61: `ParamTarget::Literal` (ADR-15761).
    // 62: `CompiledFunction` gained `inner_subs_are_closures` (#17497).
    // 63: `OpCode::CallOnCodeVar` gained `local_slot`.
    // 64: `CompiledDeclExpr` gained `reads_attributes`.
    // 65: `CompiledCode` lost `type_body_written_lexicals` (ADR-16595 slice 5).
    // 66: `OpCode::StashVarDeclInit` gained `keep_raw` and `OpCode::ApplyVarTrait`
    // gained `raw_init` (ADR-10779 D3).
    // 67: `OpCode::MarkSigillessBindSource` lost its name operand and
    // `OpCode::MarkSigillessBind` gained `from_stack` (ADR-10779 D3).
    // 69: `Stmt::TempMethodAssign`'s value became optional and it gained
    // `is_let` (#18392).
    // 70: `CompiledSubDeclPlan` gained `block_operator_set` (#17771).
    // 71: `Expr::Subst` / `NonDestructiveSubst` `nth`/`x` became expressions
    // (#18816); `Expr::MatchRegexDynamicAdverbs` gained `nth_expr`/`x_expr`,
    // and `SerValue::RegexWithAdverbs` lost `repeat`/`nth` (#18833).
    // 72: `CompiledCode` gained `declared_in_block` (#18083).
    // 73: TRIR's `TrInnerCall` / `TrMethodCall` gained `line` (#18080).
    // 74: compile inputs record the static-outer latch (#19166); an older
    // entry compiled unlatched lacks the question and must not be served.
    // 75: TRIR gained the fused constant-add ops `AddLocalIC`/`AddRefIC` and
    // their in-place forms (#8673).
    // 76: TRIR gained `JumpAtPosIOuter`, `JumpCmpOrdAtRefC`/`SlotC`,
    // `CopyObjLocal` and `UnboxILocal` (#8673).
    // 77: `CompiledCode` gained `readonly_loop_params` (#19406).
    // 78: TRIR gained `ShiftCopyRun`/`ScanAtPosIRef`, the typed class and
    // string ops (`FindCClassS`, `IsCClassS`, `IndexS`, `StrToCodesS`,
    // `StrFromCodesS`, `P6ScalarWithValueS`), and `TrChunk::copy_masks`
    // (#8673).
    // 79: `OpCode::NqpIsTypeC` (an `nqp::istype` site with a constant type
    // operand, #8673) shifts the `OpCode` discriminants after `NqpCreateC`.
    // 80: write-through calls use Expr::LvalueCall (ADR-17198).
    // 81: ItemizeVar carries the compiler-resolved source slot (#8087).
    // 82: `SubScope::WrittenMy` and `OpCode::ApplyVarTrait { scope }` (#20471).
    // 83: `TrChunk` gained `lexical_routines` (ADR-20992, frame-lexical
    // calls out of a TRIR body).
    // 84: `TrOuter` gained `written` and `TrOp` gained `StoreOuter`
    // (ADR-20992 B.3's write half).
    // 85: `TrOp` gained `ForInit` and `ForNext` (ADR-20992 B.2).
    // 86: `TrOp` gained `CallDefined` (ADR-20992 B.1), which shifts the
    // discriminants after `TruthyDefined`.
    // 87: `TrOp` gained `MakeClosure` and `TrChunk` gained `closures`
    // (ADR-20992 B.6).
    // 88: `Stmt` gained `LanguageVersion` (#21127), which shifts
    // the discriminants after it.
    // 89: `Stmt` gained `WillGroup` (ADR-21128 slice 2), which shifts the
    // discriminants after `SyntheticBlock`.
    // 90: `SigParam` gained `target` (#21126).
    // 91: `OpCode::KeyUpvalueAt` (#21212) shifts the `OpCode` discriminants
    // after `KeyUpvalue`.
    // 92: `CompiledClassDeclPlan` gained `is_grammar` (#21410).
    // 93: `Stmt` gained `BindGroup` and `ReadonlyBindGroup` (ADR-21128
    // slice 3), which shift the discriminants after `WillGroup`.
    // 94: `Stmt` gained `DestructureGroup` (ADR-21128 slice 4).
    // 95: `Stmt` gained `GroupDecl` (ADR-21128 slice 5).
    // 96: `BindingDesc` gained `local_constraint` (#14702).
    // 97: `Stmt` gained `TermDeclGroup` (ADR-21128 slice 6).
    // 98: `CompiledFunction` gained `keeps_returned_proxy` (#21684).
    // 99: `CompiledCode` gained `block_lexical_routines` (ADR-20766).
    // 100: `Stmt` gained `MethodAssignGroup` (ADR-21128 slice 7).
    // 101: `CompiledClassDeclPlan` gained `in_nested_scope` (#22010).
    // 102: `Stmt` gained `LoopCondDeclGroup` (ADR-21128 slice 8).
    // 103: `CompiledSubDeclPlan` gained `mainline_block` (ADR-20766).
    // 104: `Stmt` gained `AttributeDeclGroup` (ADR-21128 slice 9).
    // 105: `Stmt` gained `DeclCompoundGroup` (ADR-21128 §6.10).
    // 106: `Stmt` gained `PackageHeaderGroup` (ADR-21128 slice 10).
    // 107: `TrInlineRegion` gained `line` (#22111).
    // 108: `CompiledAttrDecl` gained `handle_exprs` (#21992).
    // 109: `DocComment` (in `ParseEffects::decl_docs`) gained `line`.
    // 110: `CompiledCode` gained `return_spec_capture_free` (ADR-21102).
    // 111: `LexicalStashRoutines` gained `Keyed` (#9171).
    // 112: `CompiledCode` gained `param_types_capture_free`.
    // 113: `TrReturnCheck` gained `cached_package` (ADR-21102 §2.5).
    // 114: `OpCode::SetUpvalue` (#18274).
    // 115: `Expr` gained `Host` (ADR-21905 D2).
    // 116: `OpCode::MopMacro` (ADR-22082).
    // 117: `Literal` holds common kinds natively, not as a `Value` (ADR-21905 D2).
    // 120: regex literals in the AST are `RegexLit`s, not `Value`s (ADR-21905 slice 6b).
    // 121: a parse-time lowered RakuAST statement holds a `Literal` (ADR-21905 slice 7).
    // 122: `FastParamCheck` gained `Nominal`, and subs set `param_types_capture_free` (ADR-22584).
    // 123: a call's modifier constant is unshared, which `uses_routine_state` relies on (ADR-22636).
    // 124: the light named-call plan's `NamedParamBind` gained `deferred`.
    // 125: `ParseEffects` lost `warnings` (a cache hit is silent, #22945).
    // 126: `CompiledFunction` gained `multi_trir` (#22600).
    // 128: `OpCode::StashVarDeclInit` gained `hash` (#23081).
    // 129: `MetaAssignIdentity` gained the integer infixes and `x` (#23106).
    // 130: `OpCode::MakeRealArrayOfVar` (#23096).
    // 131: `ForLoopSpec` gained `source_has_bare_items` (#23107).
    // 132: a parameter records the declaration its written type names (#23111).
    // 133: `TrParam` gained `bind` (#23186).
    // 134: a call site records its bare named arguments (#23158).
    // 135: a chunk lists its read-modify-write element stores (#23158).
    // 136: `OpCode::ArrayElementCells` (#23155).
    // 137: `ButMixin`, `Does` and `DoesVar` gained `tuple` (#23160).
    // 138: `TypeNameSubscript` replaced `WrapGroupedRoleArg` (#23159),
    //      `IndexSpelling` gained `DottedBareword`, and `CompiledCode`
    //      gained `type_term_names`.
    // 139: `ForElementSource` (#23183).
    // 140: a compound store site says what the store does (#23183).
    // 142: an attribute group's members keep their own types and traits (#23182).
    // 143: `OpCode::AssignTargets` and `AssignThroughTargets` (#23204).
    // 144: `Stmt::Import` gained `arg`, `OpCode::ImportModule` gained
    // `names_only`, a regex interpolation gained `bare` (#23182).
    // 145: `NamedParamBind` gained `coerces` (#23196).
    // 146: `MetaAssignIdentity::EmptyMinmax` (#23232).
    // 147: `EnumDecl` and `SignatureVar` gained `complaint` (#23262).
    // 148: `OpCode::SmartMatchExpr` lost `rhs_numeric_literal` (#23295).
    // 149: `OpCode::CheckCodeVarValue` checks what a `&` variable is given (#23303).
    // 150: `OpCode::ForBufElements` (#23277).
    // 151: `OpCode::FatalizeSlice`, `NoteSliceIndex`, `ForLoopSpec::fatal_items`
    // (#23331), `GetUpvalueDeferred`, `GetLexFreeDeferred` (#23307).
    // 152: `OpCode::MetaOpAssign` gained `right_outer` (#23320).
    // 153: `CompoundStore::WriteBack` marks a store the compiler added (#23408).
    // 154: `OpCode::SetCallerVar` gained a field (#23397).
    // 155: `OpCode::HeldCells` (#23277).
    // 156: `TrOp::BoxB` (#23550).
    // 157: `ForLoopSpec::failed_source` (#23496).
    // 158: `OpCode::BindCallerVar` and `GetDynamicVar` are gone (#23523).
    // 159: `OpCode::HyperFuncOp` pushes whether to store the left value.
    // 160: `OpCode::ShareLaterDecl`, `BoxOuterRef` gained `ahead` (#23567).
    // 161: `Stmt::EnumDecl` gained `decl_id` (#23541).
    // 162: `Spelling` lost `HyperSlip`, which shifted its later variants (156 on
    //      `main`).
    // 163: `OpCode::AssignThroughLocal`, `LocalHoldsContainer`, `StepThroughLocal` (#23584).
    // 164: `Stmt::TempMethodAssign` gained `method_expr` (#23521).
    // 165: `OpCode::ListRepeat` gained `fresh` (#23527).
    // 166: `OpCode::FlipFlopExpr` keeps its state in a slot (#23506), and a class
    //      plan has `implicit_grammar_parent` (#23539).
    const CACHE_FORMAT_VERSION: u32 = 166;
    // The exe mtime cannot change while this process runs, so stat it once —
    // every cache validation used to re-stat the (large) binary per module.
    static VERSION: std::sync::OnceLock<String> = std::sync::OnceLock::new();
    VERSION
        .get_or_init(|| {
            let exe_stamp = std::env::current_exe()
                .and_then(std::fs::metadata)
                .and_then(|m| m.modified())
                .ok()
                .and_then(|t| t.duration_since(std::time::UNIX_EPOCH).ok())
                .map(|d| d.as_nanos())
                .unwrap_or(0);
            format!(
                "{}+cf{}+fe{}+exe{}{}",
                env!("CARGO_PKG_VERSION"),
                CACHE_FORMAT_VERSION,
                crate::rakuast::frontend::cache_tag(),
                exe_stamp,
                crate::trir_ir::inline_cache_tag()
            )
        })
        .clone()
}
