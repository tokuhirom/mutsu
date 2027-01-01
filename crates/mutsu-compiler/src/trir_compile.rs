//! AST -> [`TrChunk`]: the resolution pass of ADR-0110 §3.
//!
//! Conservative and all-or-nothing (ADR-0110 §4): every construct this
//! compiler does not *prove* it can execute with static operand kinds makes
//! the whole routine decline, and a declined routine takes today's untyped
//! path unchanged. There is therefore no fallback arm anywhere below — the
//! only two outcomes are a complete chunk and `None`.

use std::collections::{HashMap, HashSet};

use crate::ast::{ParamDef, Stmt};
use crate::symbol::Symbol;
use crate::trir_ir::{TrChunk, TrKind, TrOp, TrOuter, TrParam, TrParamCheck};
use crate::value::Value;

/// Where a name resolves inside the routine being compiled.
#[derive(Debug, Clone, Copy)]
pub(super) struct Binding {
    slot: u16,
    kind: TrKind,
}

pub struct TrirCompiler<'a> {
    ops: Vec<TrOp>,
    /// The line of the statement being compiled (its `Stmt::SetLine`), which
    /// each call site records (`TrInnerCall::line`). 0 before the first one.
    pub(super) cur_line: u32,
    constants: Vec<Value>,
    locals: HashMap<String, Binding>,
    outers: Vec<TrOuter>,
    outer_index: HashMap<String, u16>,
    n_native: u16,
    n_obj: u16,
    params: Vec<TrParam>,
    /// The parameters whose bare read as the routine's value is a fresh
    /// read-only `Scalar` (#17094): the bytecode compiler's set, from the
    /// same `readonly_return_param_names`.
    readonly_return: HashSet<String>,
    /// Of `readonly_return`, the parameters of a user type: whether their
    /// return is a Scalar is a run-time question (`OpCode::ReadonlyParamCellTyped`,
    /// #20065), so a body that returns one is left to the bytecode path.
    readonly_return_user_typed: HashSet<String>,
    /// Boxed slots this body assigns to after their declaration.
    obj_written: Vec<bool>,
    /// Boxed slots whose declaration is native `str`, rather than untyped.
    pub(super) native_str_slots: HashSet<u16>,
    /// The calls this body makes, indexed by `CallTr`/`CallGen`.
    pub(super) calls: Vec<crate::trir_ir::TrInnerCall>,
    /// Routines this compile has already registered with a chunk, so a call
    /// to one can be linked statically (ADR-0110 §3.3).
    pub(super) routines: Option<&'a TrirRoutineMap>,
    /// The compile's function table, for reading a resolved callee's
    /// signature.
    pub(super) fns: Option<&'a crate::opcode::CompiledFns>,
    /// The first construct that made this routine decline, recorded only when
    /// `MUTSU_TRIR_DUMP` asked. Widening the admitted set is otherwise a
    /// guessing game: "declined" alone does not say which of a hundred nodes
    /// in a JSON::Fast scanner was the one.
    pub(super) why: Option<String>,
    /// Whether the value the last `compile_expr` left on a bank came from an
    /// `nqp::` op. Only such a value may be narrowed from boxed to native
    /// ([`Self::coerce`]): `nqp`'s own `iarg` coercion IS those ops'
    /// semantics, where the general binder would reject the same narrowing
    /// on a `my int $x = <arbitrary boxed>`.
    pub(super) nqp_sourced: bool,
    /// Set with [`Self::nqp_sourced`] when the op that produced the value
    /// returns a native int by NQP's own convention (see
    /// `nqp::nqp_op_returns_int`). Only such a value is narrowed where the
    /// VALUE, not merely its truth, is the result: a `&&` / `||` operand.
    pub(super) nqp_int_result: bool,
    /// Set while compiling an expression that is DIRECTLY an `nqp::` op's
    /// operand, and consumed by the sigilless-parameter read it admits.
    pub(super) nqp_operand: bool,
    /// Every read of a sigilless parameter: `(slot, index of the load op)`.
    /// Decides [`TrParam::value_at_entry`] once the body is compiled.
    pub(super) sigilless_reads: Vec<(u16, usize)>,
    /// The routine declares `--> Nil`, so every `return` discards its value.
    pub(super) returns_nil: bool,
    /// The routine declares a definite return value (`--> True`): the body
    /// runs for its effects and the routine answers this constant.
    pub(super) definite_return: Option<Value>,
    /// Boxed slots bound (`:=`) to an `nqp::` op's result and never written
    /// again. A read of one is `nqp`-sourced, so `$end + 1` on
    /// `my $end := nqp::index(...)` narrows exactly as `nqp::index(...) + 1`
    /// does.
    pub(super) nqp_bound: HashSet<u16>,
    /// Boxed slots bound to what is not an `nqp::` op's result, by their
    /// declaration (`my $s := EXPR`) or after it (`$s := EXPR`). A value is
    /// immutable, so a later write is `X::Assignment::RO` in Raku: such a
    /// write declines, as one to an [`Self::nqp_bound`] slot does.
    pub(super) value_bound: HashSet<u16>,
    /// Native slots declared with a sized type (`uint32`, `int8`, ...):
    /// `(bits, signed)`. Every store wraps to the width.
    pub(super) sized: HashMap<u16, (u8, bool, &'static str)>,
    /// The call-only inner `my sub`s of this body (ADR-0113's frame
    /// lexicals), inlined at their call sites. `None` until the declaration
    /// statement has been compiled; see `inline.rs`.
    pub(super) inline_subs: HashMap<String, Option<inline::InlineSub>>,
    /// The inner subs being inlined right now, innermost last.
    pub(super) inline_stack: Vec<String>,
    /// The method calls this body makes, indexed by `MethodGen`.
    pub(super) methods: Vec<crate::trir_ir::TrMethodCall>,
    /// Addresses of the routine body's own top-level statements: only a
    /// declaration there is a frame lexical.
    top_level: HashSet<usize>,
    /// The callees inlined into this body so far (ADR-8673 D2).
    pub(super) inline_regions: Vec<crate::trir_ir::TrInlineRegion>,
    /// Slots holding an inlined callee's read-only parameter.
    pub(super) readonly_slots: Vec<(u16, TrKind)>,
    /// Ops reading an inlined callee's free variable: their index is
    /// relative to the end of this body's own free variables, which is known
    /// only once the body is compiled.
    pub(super) inline_outer_fixups: Vec<usize>,
    /// The routine's own bytecode chunk, whose closure literals are the
    /// templates [`TrOp::MakeClosure`] builds from (ADR-20992 B.6).
    pub(super) closure_templates: Option<(&'a crate::opcode::CompiledCode, &'a WhateverSites)>,
    /// The closure templates this body builds, indexed by `MakeClosure`.
    pub(super) closures: Vec<crate::trir_ir::TrClosure>,
    /// The `nqp::` loops the compile is inside (`kernel_hash_loop`).
    pub(super) nqp_loop_depth: u32,
    /// See [`TrirScope::bareword_term`].
    pub(super) bareword_term: Option<&'a dyn Fn(&str) -> BarewordTerm>,
    /// See [`TrirScope::answers_value`].
    pub(super) answers_value: Option<&'a dyn Fn(Symbol) -> bool>,
    /// See [`TrirScope::outer_is_unit`].
    pub(super) outer_is_unit: bool,
}

/// What the enclosing compile hands a routine's TRIR compile: the routines
/// already registered with a chunk and the function table (for static
/// linkage), and the body's ADR-0113 frame-lexical inner subs (for
/// inlining).
#[derive(Clone, Copy, Default)]
pub struct TrirScope<'a> {
    pub routines: Option<&'a TrirRoutineMap>,
    pub fns: Option<&'a crate::opcode::CompiledFns>,
    pub frame_lexicals: &'a [Symbol],
    /// `use fatal` where the routine is declared: TRIR declines such a body.
    pub captured_fatal_mode: bool,
    /// The routine's bytecode chunk, for the templates of its capture-free
    /// closure literals (ADR-20992 B.6). `None` declines every closure.
    pub closure_templates: Option<(&'a crate::opcode::CompiledCode, &'a WhateverSites)>,
    /// The routine's declaring package when its return type is one whose
    /// resolution needs no env (`Compiler::return_spec_env_free`): such a
    /// spec is checked through the chunk's return-spec cache
    /// (`TrReturnCheck::cached_package`). `None` declines a return type the
    /// tag check cannot classify.
    pub cached_return_package: Option<Symbol>,
    /// What a bareword of the body denotes in the routine's lexical scope.
    /// `None` leaves every bareword to its run-time resolution.
    pub bareword_term: Option<&'a dyn Fn(&str) -> BarewordTerm>,
    /// Whether a call of the named sub is known to answer a value, never a
    /// container it was handed. `None` knows no sub.
    pub answers_value: Option<&'a dyn Fn(Symbol) -> bool>,
    /// Whether the routine is declared at a compunit's top level
    /// (`CompiledCode::outer_is_unit`).
    pub outer_is_unit: bool,
    /// See `TrReturnCheck::written`.
    pub written_return_type: Option<&'a str>,
}

/// What the routine's lexical scope says of a bareword
/// (`Compiler::trir_bareword_term`).
#[derive(Debug)]
pub enum BarewordTerm {
    /// A value known at compile time: a folded `constant`, or the type
    /// declared around the routine.
    Known(crate::value::Value),
    /// A binding of an enclosing scope with no compile-time value. A TRIR
    /// body has no read of it, so it declines.
    Binding,
    /// A type or an enum key a scope around the routine declares, under the
    /// name the registry has it by (`CompiledCode::written_type_words`).
    Written(Symbol),
    /// Nothing the scope declares: resolved by name at run time.
    ByName,
}

/// `(routine name, positional arity)` -> its `CompiledFns` key and body
/// fingerprint.
pub type TrirRoutineMap = HashMap<(String, usize), (Symbol, u64)>;

impl<'a> TrirCompiler<'a> {
    /// Compile `body` under `param_defs` to a [`TrChunk`], or decline.
    ///
    /// `name` is the routine's name, used only in error messages.
    pub fn compile(
        name: Symbol,
        param_defs: &[ParamDef],
        params: &[String],
        return_type: Option<&str>,
        body: &[Stmt],
        scope: TrirScope<'a>,
    ) -> Option<TrChunk> {
        let TrirScope {
            routines,
            fns,
            frame_lexicals,
            captured_fatal_mode,
            closure_templates,
            cached_return_package,
            bareword_term,
            answers_value,
            outer_is_unit,
            written_return_type,
        } = scope;
        // Under `use fatal` every call result passes through FATALIZE, which
        // the bytecode compiler emits (`OpCode::FatalizeCallResult`) and TRIR
        // does not model, so such a routine stays on the interpreter (#19910).
        if !TrChunk::enabled() || captured_fatal_mode {
            return None;
        }
        // A legacy bare-name parameter list carries no types at all, so
        // nothing here could be proved; and a signature mixing the two never
        // occurs (`CompiledFunction`'s own invariant).
        if !params.is_empty() && param_defs.is_empty() {
            return None;
        }
        // ADR-0110 §7 Stage 1 supports only `Nil` and an unconstrained
        // return; a nominal return type needs the general path's coercion.
        // A definite VALUE (`--> True`) needs none: the body's value is
        // discarded and the constant answered, which is what #9074 does on
        // the light call path.
        // A nominal return type the light return check serves by itself
        // (`--> Bool:D`, `--> Str`) is checked on the way out of the routine
        // (`run_trir_routine`), by that same check. Any other one (a user
        // class, a subset, a coercion) still declines.
        let mut return_check = None;
        let definite_return = match return_type {
            None | Some("Nil") => None,
            Some("True") => Some(Value::TRUE),
            Some("False") => Some(Value::FALSE),
            Some(rt) if crate::opcode::fast_param_check::is_fast_return_type_name(rt) => {
                let (fast, smiley) = crate::opcode::CompiledFunction::return_fast_plan(Some(rt));
                return_check = Some(crate::trir_ir::TrReturnCheck {
                    spec: rt.to_string(),
                    fast,
                    smiley,
                    cached_package: None,
                    written: None,
                    line: 0,
                });
                None
            }
            // A type whose resolution needs no env and that is no definite
            // value is checked through the chunk's return-spec cache on the
            // way out (`finish_trir_routine`, ADR-21102 §2.5).
            Some(rt)
                if cached_return_package.is_some()
                    && crate::compiler::Compiler::is_definite_return_spec(rt) == Some(false) =>
            {
                return_check = Some(crate::trir_ir::TrReturnCheck {
                    spec: rt.to_string(),
                    fast: None,
                    smiley: None,
                    cached_package: cached_return_package,
                    written: written_return_type.map(str::to_string),
                    line: 0,
                });
                None
            }
            Some(_) => return None,
        };
        let mut c = TrirCompiler {
            bareword_term,
            answers_value,
            outer_is_unit,
            ops: Vec::new(),
            constants: Vec::new(),
            locals: HashMap::new(),
            outers: Vec::new(),
            outer_index: HashMap::new(),
            n_native: 0,
            n_obj: 0,
            params: Vec::new(),
            readonly_return: crate::compiler::readonly_return_params::readonly_return_param_names(
                params, param_defs, body,
            ),
            readonly_return_user_typed: HashSet::new(),
            obj_written: Vec::new(),
            native_str_slots: HashSet::new(),
            calls: Vec::new(),
            cur_line: 0,
            routines,
            fns,
            why: None,
            nqp_sourced: false,
            nqp_int_result: false,
            nqp_operand: false,
            sigilless_reads: Vec::new(),
            returns_nil: return_type == Some("Nil") || definite_return.is_some(),
            definite_return,
            nqp_bound: HashSet::new(),
            value_bound: HashSet::new(),
            sized: HashMap::new(),
            inline_subs: HashMap::new(),
            inline_stack: Vec::new(),
            methods: Vec::new(),
            top_level: body.iter().map(|s| s as *const Stmt as usize).collect(),
            inline_regions: Vec::new(),
            readonly_slots: Vec::new(),
            inline_outer_fixups: Vec::new(),
            closure_templates,
            closures: Vec::new(),
            nqp_loop_depth: 0,
        };
        c.readonly_return_user_typed =
            crate::compiler::readonly_return_params::readonly_return_param_user_types(
                &c.readonly_return,
                param_defs,
            )
            .into_keys()
            .collect();
        c.collect_inline_subs(body, frame_lexicals);
        if c.declare_params(param_defs).is_none() {
            return c.declined(name);
        }
        let returns_nil = c.returns_nil;
        let Some(last) = c.compile_body(body, returns_nil) else {
            return c.declined(name);
        };
        // The routine's value: `--> Nil` discards it, otherwise the last
        // statement's value is the result.
        match (returns_nil, last) {
            (true, _) if c.definite_return.is_some() => c.push_definite_return(),
            (true, _) | (false, None) => c.ops.push(TrOp::ReturnNil),
            (false, Some(TrKind::Int)) => c.ops.push(TrOp::ReturnI),
            (false, Some(TrKind::Num)) => c.ops.push(TrOp::ReturnN),
            (false, Some(TrKind::Obj)) => c.ops.push(TrOp::ReturnObj),
        }
        c.apply_inline_outer_fixups();
        c.mark_sigilless_value_at_entry();
        if let Some(check) = &mut return_check {
            check.line = c.cur_line;
        }
        let mut ops = peephole::optimize(std::mem::take(&mut c.ops));
        let mut copy_masks = peephole_copy_loop::fuse_copy_loops(&mut ops);
        index_scan::fuse_index_scans(&mut ops, &mut copy_masks);
        // Last: every pass above knows the plain `Jump` alone.
        let counted = kernel_int_loop::count_int_loops(&mut ops, &c.params);
        Some(TrChunk {
            loop_heat: crate::trir_ir::loop_heat::LoopHeat::new(counted),
            id: crate::trir_ir::next_chunk_id(),
            ops,
            constants: c.constants,
            n_native: c.n_native,
            n_obj: c.n_obj,
            params: c.params,
            outers: c.outers,
            name,
            calls: c.calls,
            methods: c.methods,
            def_file: std::sync::OnceLock::new(),
            is_hidden_from_backtrace: false,
            return_check,
            inline_regions: c.inline_regions,
            readonly_slots: c.readonly_slots,
            copy_masks,
            lexical_routines: std::sync::OnceLock::new(),
            closures: c.closures,
            method_sites: Default::default(),
            return_cache: Default::default(),
        })
    }

    /// Report the recorded decline reason (when asked) and answer `None`.
    fn declined(&self, name: Symbol) -> Option<TrChunk> {
        if std::env::var("MUTSU_TRIR_WHY").is_ok() {
            let why = self.why.as_deref().unwrap_or("an unrecorded construct");
            eprintln!("trir: {} declined on {why}", name.as_str());
        }
        None
    }

    /// Record the first construct that could not be proved.
    pub(super) fn note_decline(&mut self, what: impl FnOnce() -> String) {
        if self.why.is_none() {
            self.why = Some(what());
        }
    }

    fn alloc(&mut self, name: &str, kind: TrKind) -> u16 {
        let slot = if kind.is_native() {
            let s = self.n_native;
            self.n_native += 1;
            s
        } else {
            let s = self.n_obj;
            self.n_obj += 1;
            self.obj_written.push(false);
            s
        };
        self.locals.insert(name.to_string(), Binding { slot, kind });
        slot
    }

    pub(super) fn outer(&mut self, name: &str) -> u16 {
        if let Some(i) = self.outer_index.get(name) {
            return *i;
        }
        let i = self.outers.len() as u16;
        self.outers.push(TrOuter {
            name: Symbol::intern(name),
            written: false,
        });
        self.outer_index.insert(name.to_string(), i);
        i
    }

    pub(super) fn add_const(&mut self, v: Value) -> u32 {
        let i = self.constants.len() as u32;
        self.constants.push(v);
        i
    }

    /// Compile a statement list, answering the kind the LAST statement left
    /// on a bank (`None` when it left nothing).
    fn compile_body(&mut self, body: &[Stmt], sink_all: bool) -> Option<Option<TrKind>> {
        let mut last: Option<TrKind> = None;
        // Index of the final value-bearing statement, so every earlier one can
        // be sunk.
        let value_stmts: Vec<usize> = body
            .iter()
            .enumerate()
            .filter(|(_, s)| !matches!(s, Stmt::SetLine(..)) && !s.is_routine_traits())
            .map(|(i, _)| i)
            .collect();
        let final_idx = value_stmts.last().copied();
        for (i, stmt) in body.iter().enumerate() {
            match stmt {
                Stmt::SetLine(line, _) => {
                    self.cur_line = u32::try_from(*line).unwrap_or(0);
                    continue;
                }
                // The written-traits record is not code. The traits that change
                // how a call runs are declined by the caller, off the
                // execution fields the parser folded them into.
                stmt if stmt.is_routine_traits() => {
                    // The value of the block is checked, which TRIR does not do.
                    if crate::ast::block_return::declared(std::slice::from_ref(stmt)).is_some() {
                        return None;
                    }
                    continue;
                }
                Stmt::Expr(e) => {
                    if !sink_all && Some(i) == final_idx {
                        let kind = self.compile_expr_tail(e)?;
                        last = Some(self.wrap_readonly_return(e, kind)?);
                    } else {
                        self.compile_expr_sink(e)?;
                    }
                }
                Stmt::VarDecl { .. } => {
                    let keep = !sink_all && Some(i) == final_idx;
                    last = self.compile_var_decl(stmt, keep)?;
                }
                Stmt::Assign {
                    name,
                    expr,
                    op: crate::ast::AssignOp::Bind,
                    ..
                } => {
                    let kind = self.compile_bind(name, expr)?;
                    if !sink_all && Some(i) == final_idx {
                        last = Some(kind);
                    } else {
                        self.drop_top(kind);
                        last = None;
                    }
                }
                // `x = 5` of a `\x`: the target is the parameter or term, whose
                // container (or value) TRIR does not hold, never a `$x`.
                Stmt::Assign {
                    name,
                    target_is_sigilless: true,
                    ..
                } => {
                    self.note_decline(|| format!("assignment to the sigilless {name}"));
                    return None;
                }
                Stmt::Assign { name, expr, op, .. } => {
                    if !matches!(op, crate::ast::AssignOp::Assign) {
                        self.note_decline(|| format!("compound assignment {op:?}"));
                        return None;
                    }
                    let Some(Binding { slot, kind }) = self.binding_of(name) else {
                        self.compile_outer_assign(name, expr)?;
                        if !sink_all && Some(i) == final_idx {
                            let idx = self.outer(name);
                            self.ops.push(TrOp::LoadOuter(idx));
                            last = Some(TrKind::Obj);
                        } else {
                            last = None;
                        }
                        continue;
                    };
                    if self.slot_is_readonly_param(slot, kind) {
                        self.note_decline(|| {
                            format!("assignment to the read-only parameter {name}")
                        });
                        return None;
                    }
                    self.check_not_bound(slot, kind, name)?;
                    let got = self.compile_expr_for(expr, kind)?;
                    let tn = self.native_type_name(slot);
                    self.coerce_store(got, kind, tn)?;
                    if kind == TrKind::Obj && !name.starts_with(['@', '%']) {
                        self.itemize_assigned(got, expr);
                    }
                    self.store(slot, kind);
                    if !sink_all && Some(i) == final_idx {
                        self.load(slot, kind);
                        last = Some(kind);
                    }
                }
                Stmt::If {
                    cond,
                    then_branch,
                    else_branch,
                    binding_var: None,
                    is_statement_modifier,
                    ..
                } => {
                    // Only in sink position. A trailing `if`/`elsif`/`else`
                    // IS the routine's value in Raku, and compiling its
                    // branches for effect and then returning `Nil` is a wrong
                    // answer, not a missing optimization — `sub sel($a, $b) {
                    // if $a && $b { "both" } elsif ... }` answered `Nil` for
                    // every call after the first (the first runs untyped,
                    // before the call site is linked to TRIR).
                    if !sink_all && Some(i) == final_idx {
                        self.note_decline(|| {
                            "a trailing `if` statement, whose value is the routine's".to_string()
                        });
                        return None;
                    }
                    self.compile_if(cond, then_branch, else_branch, *is_statement_modifier)?;
                }
                // `die EXPR` is a call, and compiling it as one is what lets a
                // routine whose hot loop is typed keep its cold error path
                // instead of declining for it.
                Stmt::Die(e) => {
                    let args = match e {
                        crate::ast::Expr::ArrayLiteral(args) => args.as_slice(),
                        one => std::slice::from_ref(one),
                    };
                    self.compile_routine_call("die", args)?;
                    self.ops.push(TrOp::PopObj);
                }
                // A call-only inner `my sub` (ADR-0113): inlined at its call
                // sites, so its declaration emits nothing.
                Stmt::SubDecl { name, .. }
                    if self.top_level.contains(&(stmt as *const Stmt as usize))
                        && self.inline_subs.contains_key(name.as_str()) =>
                {
                    self.declare_inline_sub(stmt)?;
                }
                // A `given` block's value is its last statement's (or a
                // `succeed`'s), which TRIR does not track: sink position only.
                Stmt::Given {
                    topic,
                    body,
                    is_statement_modifier,
                    ..
                } => {
                    if !sink_all && Some(i) == final_idx {
                        self.note_decline(|| {
                            "a trailing `given` statement, whose value is the routine's".to_string()
                        });
                        return None;
                    }
                    self.compile_given(topic, body, *is_statement_modifier)?;
                }
                // A `for` yields the list of its iterations' values, which
                // TRIR does not build, so only in sink position.
                Stmt::For { .. } => {
                    if !sink_all && Some(i) == final_idx {
                        self.note_decline(|| {
                            "a trailing `for` statement, whose value is the routine's".to_string()
                        });
                        return None;
                    }
                    self.compile_for(stmt)?;
                }
                // `my \x := EXPR`, which the parser wraps in a non-lexical
                // statement sequence.
                Stmt::BindGroup(stmts) if Self::is_sigilless_local_decl(stmts) => {
                    self.compile_sigilless_local(&stmts[0])?;
                    if !sink_all && Some(i) == final_idx {
                        self.note_decline(|| {
                            "a trailing sigilless declaration, whose value is the routine's"
                                .to_string()
                        });
                        return None;
                    }
                    last = None;
                }
                Stmt::Return(e) => {
                    self.compile_return(std::slice::from_ref(e))?;
                    // A `return` ends this statement list's value flow; a
                    // following statement is dead but still has to compile,
                    // and `last` stays whatever the tail yields.
                }
                other => {
                    self.note_decline(|| format!("statement {}", dump::discriminant_of(other)));
                    return None;
                }
            }
        }
        Some(last)
    }

    /// `if COND { ... } else { ... }` as a statement. Both branches are
    /// compiled in sink position: an `if` statement's own value is not one
    /// TRIR tracks, and every JSON::Fast use of it is for effect.
    fn compile_if(
        &mut self,
        cond: &crate::ast::Expr,
        then_branch: &[Stmt],
        else_branch: &[Stmt],
        is_statement_modifier: bool,
    ) -> Option<()> {
        match self.try_compile_with_cond(cond) {
            Some(compiled) => compiled?,
            None => {
                self.compile_truth(cond)?;
            }
        }
        let branch_at = self.ops.len();
        self.ops.push(TrOp::JumpIfFalseI(0));
        // A branch is a block, whose `my $x` ends with it: a read after the `if`
        // is of the outer `$x`. A statement modifier has no block.
        let outer = (!is_statement_modifier).then(|| self.locals.clone());
        self.compile_body(then_branch, true)?;
        if let Some(outer) = &outer {
            self.locals.clone_from(outer);
        }
        let jump_end_at = self.ops.len();
        self.ops.push(TrOp::Jump(0));
        let else_at = self.ops.len() as u32;
        self.compile_body(else_branch, true)?;
        if let Some(outer) = outer {
            self.locals = outer;
        }
        let end = self.ops.len() as u32;
        match &mut self.ops[branch_at] {
            TrOp::JumpIfFalseI(x) => *x = else_at,
            _ => return None,
        }
        match &mut self.ops[jump_end_at] {
            TrOp::Jump(x) => *x = end,
            _ => return None,
        }
        Some(())
    }

    /// Insert `op` at `at`, keeping every jump target pointing at the same
    /// instruction.
    ///
    /// Needed by the two branch forms: a `then` arm whose kind differs from
    /// the `else` arm's has to be boxed BEFORE its jump to the join, and by
    /// then the arm is already emitted. Targets are absolute indices, so
    /// everything at or past the insertion point moves by one.
    pub(super) fn insert_op(&mut self, at: usize, op: TrOp) {
        self.ops.insert(at, op);
        let at = at as u32;
        // Every jump form, an inlined callee's join included (ADR-8673 D2).
        for o in &mut self.ops {
            if let Some(t) = o.target_mut()
                && *t >= at
            {
                *t += 1;
            }
        }
    }

    /// Reconcile two branch arms that left different kinds, answering the
    /// common kind and how many ops were inserted AT OR BEFORE `then_end` —
    /// which every index the caller recorded from `then_end` onwards has to
    /// be shifted by. `then_end` is where the `then` arm's jump to the join
    /// sits, so a box for that arm goes immediately before it; a box for the
    /// `else` arm goes on the end and shifts nothing, and reading the shift
    /// off `then_kind != else_kind` got that second case wrong — the caller
    /// then found something other than its own `Jump` under the shifted index
    /// and declined the whole routine. `JSON::Fast`'s scanners are exactly
    /// that shape (`nqp::if(cond, die-helper(...), $pos)`: a boxed `then`
    /// against a native `else`), so the slip cost the routine that motivated
    /// the stage.
    pub(super) fn unify_arms(
        &mut self,
        then_kind: TrKind,
        else_kind: TrKind,
        then_end: usize,
    ) -> Option<(TrKind, usize)> {
        if then_kind == else_kind {
            return Some((then_kind, 0));
        }
        // Box whichever arm is native. An `int`/`num` pair is not unified:
        // widening one side would change which arithmetic the consumer does.
        match (then_kind, else_kind) {
            (TrKind::Int, TrKind::Obj) => {
                self.insert_op(then_end, TrOp::BoxI);
                Some((TrKind::Obj, 1))
            }
            (TrKind::Num, TrKind::Obj) => {
                self.insert_op(then_end, TrOp::BoxN);
                Some((TrKind::Obj, 1))
            }
            (TrKind::Obj, TrKind::Int) => {
                self.ops.push(TrOp::BoxI);
                Some((TrKind::Obj, 0))
            }
            (TrKind::Obj, TrKind::Num) => {
                self.ops.push(TrOp::BoxN);
                Some((TrKind::Obj, 0))
            }
            _ => {
                self.note_decline(|| {
                    format!("branch arms of different native kinds ({then_kind:?}/{else_kind:?})")
                });
                None
            }
        }
    }
}

mod attr;
mod binary;
mod call;
mod closure;
pub use closure::{WhateverSites, admits_inner_closures};
mod dump;
mod expr;
mod for_loop;
mod index_scan;
mod inline;
mod inline_call;
mod inline_remap;
mod kernel_hash_loop;
mod kernel_int_loop;
mod method;
mod nqp;
mod nqp_local_str;
mod nqp_native_operand;
mod nqp_typed;
mod params;
pub mod peephole;
mod peephole_copy_loop;
mod ret;
mod sigilless;
mod sigilless_local;
mod slots;
mod topic;
mod truth;
mod unary;

/// Compile a routine to TRIR at declaration time, or answer `None`.
///
/// One call site (`compiler/helpers_sub_body.rs`), so the eligibility gate
/// and the chunk can never disagree about which routines have one.
pub fn compile_routine(
    name: Symbol,
    param_defs: &[crate::ast::ParamDef],
    params: &[String],
    return_type: Option<&str>,
    body: &[crate::ast::Stmt],
    scope: TrirScope<'_>,
) -> Option<std::sync::Arc<TrChunk>> {
    let chunk = TrirCompiler::compile(name, param_defs, params, return_type, body, scope);
    dump::report(name, chunk.as_ref());
    chunk.map(std::sync::Arc::new)
}
