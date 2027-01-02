use super::*;
use crate::value::LiteralValueExt;

/// `nqp::const::*` names that compile to integer literals. The values follow
/// MoarVM: the low 2 bits of a binary read/write flag are the endianness
/// (0 native, 1 little, 2 big — matching Raku's `Endian` enum, with which
/// these are `nqp::bitor_i`ed), and the size flag occupies the bits above
/// (`1 << (flags >> 2)` bytes).
pub fn nqp_const_value(name: &str) -> Option<i64> {
    let konst = name.strip_prefix("nqp::const::")?;
    if let Some(v) = crate::compile_shared::control_const_value(konst) {
        return Some(v);
    }
    if let Some(v) = super::compile_inputs::uname_const_value(konst) {
        return Some(v);
    }
    if let Some(v) = crate::value::sig_elem_flags::sig_elem_const(konst) {
        return Some(v);
    }
    // Cost: O(1) at run time (every constant folds to an integer literal at compile time).
    Some(match konst {
        "BINARY_ENDIAN_NATIVE" => 0,
        "BINARY_ENDIAN_LITTLE" => 1,
        "BINARY_ENDIAN_BIG" => 2,
        "BINARY_SIZE_8_BIT" => 0,
        "BINARY_SIZE_16_BIT" => 4,
        "BINARY_SIZE_32_BIT" => 8,
        "BINARY_SIZE_64_BIT" => 12,
        // MoarVM's character-class bits, as `nqp::iscclass` / `findcclass` /
        // `findnotcclass` take them (runtime/nqp_ops_text.rs implements the
        // membership rules). These are a bit SET: `CCLASS_ANY` is every bit.
        "CCLASS_UPPERCASE" => 1,
        "CCLASS_LOWERCASE" => 2,
        "CCLASS_ALPHABETIC" => 4,
        "CCLASS_NUMERIC" => 8,
        "CCLASS_HEXADECIMAL" => 16,
        "CCLASS_WHITESPACE" => 32,
        "CCLASS_PRINTING" => 64,
        "CCLASS_BLANK" => 256,
        "CCLASS_CONTROL" => 512,
        "CCLASS_PUNCTUATION" => 1024,
        "CCLASS_ALPHANUMERIC" => 2048,
        "CCLASS_NEWLINE" => 4096,
        "CCLASS_WORD" => 8192,
        "CCLASS_ANY" => 65535,
        // QRegex::NFA edge types (`nqp::const::EDGE_*`), as rakudo's NQP
        // defines them; the `_M` range edges deliberately follow MoarVM's
        // numbering (22/23), not their position in this list.
        "EDGE_FATE" => 0,
        "EDGE_EPSILON" => 1,
        "EDGE_CODEPOINT" => 2,
        "EDGE_CODEPOINT_NEG" => 3,
        "EDGE_CHARCLASS" => 4,
        "EDGE_CHARCLASS_NEG" => 5,
        "EDGE_CHARLIST" => 6,
        "EDGE_CHARLIST_NEG" => 7,
        "EDGE_SUBRULE" => 8,
        "EDGE_CODEPOINT_I" => 9,
        "EDGE_CODEPOINT_I_NEG" => 10,
        "EDGE_GENERIC_VAR" => 11,
        "EDGE_CHARRANGE" => 12,
        "EDGE_CHARRANGE_NEG" => 13,
        "EDGE_CODEPOINT_LL" => 14,
        "EDGE_CODEPOINT_I_LL" => 15,
        "EDGE_CODEPOINT_M" => 16,
        "EDGE_CODEPOINT_M_NEG" => 17,
        "EDGE_CODEPOINT_M_LL" => 18,
        "EDGE_CODEPOINT_IM" => 19,
        "EDGE_CODEPOINT_IM_NEG" => 20,
        "EDGE_CODEPOINT_IM_LL" => 21,
        "EDGE_CHARRANGE_M" => 22,
        "EDGE_CHARRANGE_M_NEG" => 23,
        // Normalization forms for `nqp::strtocodes`.
        "NORMALIZE_NONE" => 0,
        "NORMALIZE_NFC" => 1,
        "NORMALIZE_NFD" => 2,
        "NORMALIZE_NFKC" => 3,
        "NORMALIZE_NFKD" => 4,
        // Filesystem stat selectors used by nqp::stat. These values follow
        // NQP's STAT_* constants (and the order used by MoarVM).
        "STAT_EXISTS" => 0,
        "STAT_FILESIZE" => 1,
        "STAT_ISDIR" => 2,
        "STAT_ISREG" => 3,
        "STAT_ISDEV" => 4,
        "STAT_CREATETIME" => 5,
        "STAT_ACCESSTIME" => 6,
        "STAT_MODIFYTIME" => 7,
        "STAT_CHANGETIME" => 8,
        "STAT_BACKUPTIME" => 9,
        "STAT_UID" => 10,
        "STAT_GID" => 11,
        "STAT_ISLNK" => 12,
        "STAT_PLATFORM_DEV" => -1,
        "STAT_PLATFORM_INODE" => -2,
        "STAT_PLATFORM_MODE" => -3,
        "STAT_PLATFORM_NLINKS" => -4,
        "STAT_PLATFORM_DEVTYPE" => -5,
        "STAT_PLATFORM_BLOCKSIZE" => -6,
        "STAT_PLATFORM_BLOCKS" => -7,
        // Field indices of the array `nqp::getrusage` fills (MoarVM's
        // `MVM_RUSAGE_*`, the order `builtins::process_rusage` produces).
        "RUSAGE_UTIME_SEC" => 0,
        "RUSAGE_UTIME_MSEC" => 1,
        "RUSAGE_STIME_SEC" => 2,
        "RUSAGE_STIME_MSEC" => 3,
        "RUSAGE_MAXRSS" => 4,
        "RUSAGE_IXRSS" => 5,
        "RUSAGE_IDRSS" => 6,
        "RUSAGE_ISRSS" => 7,
        "RUSAGE_MINFLT" => 8,
        "RUSAGE_MAJFLT" => 9,
        "RUSAGE_NSWAP" => 10,
        "RUSAGE_INBLOCK" => 11,
        "RUSAGE_OUBLOCK" => 12,
        "RUSAGE_MSGSND" => 13,
        "RUSAGE_MSGRCV" => 14,
        "RUSAGE_NSIGNALS" => 15,
        "RUSAGE_NVCSW" => 16,
        "RUSAGE_NIVCSW" => 17,
        _ => return None,
    })
}

impl Compiler {
    /// Compile the `nqp::` CONTROL-FLOW ops, which are special forms, not
    /// calls: their operands are evaluated lazily (`nqp::if` branches) or
    /// repeatedly (`nqp::while` condition/body), so compiling them as an
    /// eager-argument `Call` would both mis-evaluate side effects and lose
    /// the loop. CBOR::Simple's encoder is written entirely in this style.
    ///
    /// Returns true when `name` was such a form and has been fully compiled
    /// (one value left on the stack); false to fall through to the normal
    /// call path (the VALUE ops — `nqp::add_i` etc. — stay ordinary calls,
    /// dispatched in `runtime/nqp_ops.rs`).
    pub(super) fn try_compile_nqp_form(&mut self, name: &str, args: &[Expr]) -> bool {
        // Whether this form's value is discarded: it is a statement root (or a
        // block's tail), or a sunk operand of an enclosing form. Only the loop
        // forms' lowering depends on it; `nqp::if` passes it on to its
        // branches. See `Compiler::expr_depth`.
        let sunk = self.expr_depth <= 1;
        match name {
            // nqp::stmts(a, b, ..., z) — evaluate in order, yield the last.
            // Cost: O(1) (compiles to sequenced code + Pop; no runtime op).
            "nqp::stmts" => {
                if args.is_empty() {
                    let nil_idx = self.code.add_constant(Value::NIL);
                    self.code.emit(OpCode::LoadConst(nil_idx));
                    return true;
                }
                // Every operand is in sink position as far as a loop form is
                // concerned, the last one included: rakudo compiles a loop
                // there as a void loop (`nqp::stmts(nqp::while(...))` runs
                // eagerly and yields null), which JSON::Fast relies on to
                // `return` from inside the loop of its parse-obj.
                for (i, arg) in args.iter().enumerate() {
                    self.compile_nqp_operand(arg, true);
                    if i + 1 < args.len() {
                        self.code.emit(OpCode::Pop);
                    }
                }
                true
            }
            // nqp::if(c, t) / nqp::if(c, t, e) — lazy, value-yielding.
            // Cost: O(1) (compiles to jumps; no runtime op).
            "nqp::if" | "nqp::unless" if args.len() == 2 || args.len() == 3 => {
                // Only the condition's truth is observed (ADR-9291 D1).
                let typed = self.nqp_typed_condition(&args[0]);
                self.compile_expr(typed.as_ref().unwrap_or(&args[0]));
                let jump_else = if name == "nqp::if" {
                    self.code.emit(OpCode::JumpIfFalse(0))
                } else {
                    self.code.emit(OpCode::JumpIfTrue(0))
                };
                self.compile_nqp_operand(&args[1], sunk);
                let jump_end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(jump_else);
                match args.get(2) {
                    Some(e) => self.compile_nqp_operand(e, sunk),
                    None => {
                        let nil_idx = self.code.add_constant(Value::NIL);
                        self.code.emit(OpCode::LoadConst(nil_idx));
                    }
                }
                self.code.patch_jump(jump_end);
                true
            }
            // nqp::assign($var, value) — store into the variable's container,
            // exactly `$var = value` (rakudo's `nqp::assign` is the Scalar
            // STORE that `=` performs, minus the type check). A sigilless
            // name bound to a container (`\SELF`, a raw invocant) writes
            // through to the caller's variable, which is how
            // Object::Trampoline replaces itself with the real object.
            // Cost: O(1) (compiles to the assignment).
            "nqp::assign" if args.len() == 2 => {
                // A bareword operand is a term, spelled by its term key
                // (ADR-12441).
                let name = match &args[0] {
                    Expr::Var(name) => name.clone(),
                    Expr::BareWord(name) => crate::term_names::bareword_target_key(name),
                    // An element, or what a call answers
                    // (`nqp::getattr($obj, Class, '$!attr')` is the attribute's
                    // Scalar).
                    target => {
                        let assignment = match target {
                            Expr::Call {
                                name,
                                args: call_args,
                                ..
                            } => crate::lvalue_call::assign_named_sub(
                                name.resolve(),
                                call_args.clone(),
                                args[1].clone(),
                            ),
                            Expr::Index { .. } => {
                                match Self::assign_expr_for_lvalue(target, &args[1]) {
                                    Some(assignment) => assignment,
                                    None => return false,
                                }
                            }
                            _ => return false,
                        };
                        self.compile_expr(&assignment);
                        return true;
                    }
                };
                self.compile_expr(&Expr::AssignExpr {
                    name,
                    expr: Box::new(args[1].clone()),
                    is_bind: false,
                });
                true
            }
            // nqp::bind($var, value) — bind the variable to the value,
            // exactly `$var := value` (#11499). Yields the value. Any other
            // first operand is the error Rakudo's QAST compiler reports.
            // Cost: O(1) (compiles to the binding).
            "nqp::bind" if args.len() == 2 => {
                let name = match &args[0] {
                    Expr::Var(name) => name.clone(),
                    Expr::BareWord(name) => crate::term_names::bareword_target_key(name),
                    _ => {
                        self.compile_expr(&Expr::Call {
                            name: crate::symbol::Symbol::intern("die"),
                            args: vec![Expr::Literal(crate::ast::Literal::str_from(
                                "First child of a 'bind' op must be a variable",
                            ))],
                            listop: false,
                        });
                        return true;
                    }
                };
                self.compile_expr(&Expr::AssignExpr {
                    name,
                    expr: Box::new(args[1].clone()),
                    is_bind: true,
                });
                true
            }
            // The Rakudo `p6*` forms (#11505): each needs its operand's
            // container or the enclosing routine, which a value op never sees.
            "nqp::p6store" | "nqp::p6sink" | "nqp::p6return" | "nqp::p6invokeflat" => {
                self.try_compile_nqp_p6_form(name, args)
            }
            // The object-model forms (#11499): see nqp_object_forms.rs.
            "nqp::how" | "nqp::how_nd" | "nqp::what_nd" | "nqp::who" | "nqp::reprname"
            | "nqp::objectid" | "nqp::callmethod" | "nqp::call" => {
                self.try_compile_nqp_object_form(name, args)
            }
            // `nqp::getlexouter` with a literal name: see nqp_lexical_forms.rs.
            "nqp::getlexouter" => self.try_compile_nqp_getlexouter(args),
            "nqp::with" | "nqp::without" | "nqp::defor" => {
                self.try_compile_nqp_cond_form(name, args, sunk)
            }
            // The atomic ops that name a container (#11502): see
            // nqp_atomic_forms.rs.
            "nqp::atomicload"
            | "nqp::atomicload_i"
            | "nqp::atomicstore"
            | "nqp::atomicstore_i"
            | "nqp::atomicinc_i"
            | "nqp::atomicdec_i"
            | "nqp::atomicadd_i"
            | "nqp::cas"
            | "nqp::cas_i"
            | "nqp::atomicbindattr" => self.try_compile_nqp_atomic_form(name, args),
            // nqp::where(obj) — the object's identity integer. It is `.WHERE`
            // (rakudo's `Mu.WHERE` is `nqp::where(self)`), so it compiles to
            // that method rather than keeping a second identity scheme (#9346).
            // Cost: O(1) (the `.WHERE` method call it compiles to).
            "nqp::where" if args.len() == 1 => {
                let call = Expr::MethodCall {
                    target: Box::new(args[0].clone()),
                    name: crate::symbol::Symbol::intern("WHERE"),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                };
                self.compile_expr(&call);
                true
            }
            // nqp::eqaddr(a, b) — are the operands, as given, the same object?
            // It is `a =:= b` as an int: rakudo's `infix:<=:=>` is this op on
            // its raw operands, so a `$x` holding `@a` is a Scalar, not `@a`
            // (#17620; `container_identity.rs`).
            // Cost: O(1) plus the identity opcode's cost (stated on its arm).
            "nqp::eqaddr" if args.len() == 2 => {
                self.compile_container_identity(&args[0], &args[1]);
                self.code.emit(OpCode::NumCoerce);
                true
            }
            // The container tests: they ask about the operand's binding,
            // which the compiler keeps (`nqp_container_test.rs`, ADR-11553
            // §3.2).
            // Cost: O(1) (a literal, or a `.VAR` plus one classification op).
            "nqp::iscont" | "nqp::iscont_i" | "nqp::iscont_n" | "nqp::iscont_s"
            | "nqp::isrwcont"
                if args.len() == 1 =>
            {
                self.compile_nqp_container_test(name, &args[0])
            }
            // nqp::ifnull(a, b) — yield `a` unless it is null, in which case
            // yield `b`. A special form because `b` must not be evaluated when
            // `a` is there: rakudo's idiom is
            // `nqp::ifnull(nqp::getattr(...), nqp::bindattr(..., fresh))`,
            // which would install a fresh empty store over a live one if both
            // arms ran. mutsu has no VM-level null distinct from an undefined
            // Raku value, so "null" is tested as undefined — which also makes a
            // type object take the `b` arm.
            // Cost: O(1) (compiles to jumps; no runtime op).
            "nqp::ifnull" if args.len() == 2 => {
                self.compile_expr(&args[0]);
                // `JumpIfNotNil` peeks, so the defined value is already the
                // result on the taken path.
                let jump_keep = self.code.emit(OpCode::JumpIfNotNil(0));
                self.code.emit(OpCode::Pop);
                self.compile_expr(&args[1]);
                self.code.patch_jump(jump_keep);
                true
            }
            // nqp::handle(body, 'CATCH', handler) — evaluate the body and run
            // the handler only when it throws. NQP uses this around filesystem
            // operations such as opendir, where the handler can return an
            // empty iterator after a missing directory.
            // Cost: O(1) (compiles to a try/CATCH region; no runtime op).
            "nqp::handle" if args.len() == 3 => {
                // The category names which exceptions the handler takes: a
                // loop-control one (`'LAST'`, `'NEXT'`, `'REDO'`: Sequence::Generator's
                // `nqp::handle($!producer(), 'LAST', return IterationEnd)`)
                // catches only that control exception and lets everything
                // else, and every error, through; anything else (`'CATCH'`)
                // takes the errors.
                let control = match &args[1] {
                    Expr::Literal(v) => match v.to_string_value().as_str() {
                        "LAST" => Some("CX::Last"),
                        "NEXT" => Some("CX::Next"),
                        "REDO" => Some("CX::Redo"),
                        _ => None,
                    },
                    _ => None,
                };
                if let Some(kind) = control {
                    // The phaser comes first so the body's own value stays the last statement.
                    // TODO: rakudo's `nqp::handle` yields the handler's value when the
                    // control exception is taken; a CONTROL phaser drops it here, so only a
                    // handler that acts (`return`, a side effect) is right. The correct
                    // approach is a try region whose control arm leaves the handler's value
                    // on the stack.
                    let body = vec![
                        Stmt::Control(vec![Stmt::When {
                            cond: Expr::BareWord(kind.to_string()),
                            body: vec![Stmt::Expr(args[2].clone())],
                            is_statement_modifier: false,
                        }]),
                        Stmt::Expr(args[0].clone()),
                    ];
                    self.compile_try_with_catch_value(&body, &None);
                    return true;
                }
                let body = vec![Stmt::Expr(args[0].clone())];
                let catch = Some(vec![Stmt::Default(vec![Stmt::Expr(args[2].clone())])]);
                self.compile_try_with_catch_value(&body, &catch);
                true
            }
            // The four loop forms. Sunk (a statement, a block's tail, an
            // `nqp::stmts` operand, the body of a sunk loop), each is a plain
            // jump loop that discards the body values and yields Nil -- the
            // hot path of nqp-style ecosystem code. Anywhere else the loop's
            // value is used, and rakudo yields a lazy Seq of the body values
            // (`nqp::while(c, $i++)` in an argument is `(0, 1, 2).Seq`, and
            // binding it runs nothing until it is pulled); that is exactly
            // the `gather`-backed lowering of a `(while ...)` / `do repeat`
            // expression, so it is built here as that AST.
            // Cost: O(1) per iteration sunk (compiles to jumps; no runtime
            // op); O(1) per pulled element in value position (a gather).
            // The optional third operand is the loop's `post` step, run after
            // every iteration's body (`nqp::until(cond, body, post)`, as in
            // Iter::Able's `$idx++, nqp::if(...)`): the body then is
            // `nqp::stmts(body, post)`. The loop test runs first, so an empty
            // iteration never reaches `post`.
            "nqp::while" | "nqp::until" | "nqp::repeat_while" | "nqp::repeat_until"
                if matches!(args.len(), 2 | 3) =>
            {
                let post_body;
                let body_expr = if args.len() == 3 {
                    post_body = Expr::Call {
                        name: crate::symbol::Symbol::intern("nqp::stmts"),
                        args: vec![args[1].clone(), args[2].clone()],
                        listop: false,
                    };
                    &post_body
                } else {
                    &args[1]
                };
                let is_until = name.ends_with("until");
                let repeat = name.starts_with("nqp::repeat_");
                if sunk && super::nqp_loop_control::body_names_loop_control(body_expr) {
                    // A `last` / `next` in the body needs a registered loop:
                    // the ordinary `while` lowering, its value dropped.
                    self.compile_nqp_controlled_loop(&args[0], body_expr, is_until, repeat);
                } else if sunk && Self::nqp_loop_as_while(&args[0], body_expr, repeat) {
                    // ADR-9291 D2: the `while` statement, which loop kernels enter.
                    self.compile_nqp_while_stmt(&args[0], body_expr, is_until);
                } else if sunk {
                    self.compile_nqp_sunk_loop(&args[0], body_expr, is_until, repeat);
                } else {
                    self.compile_nqp_value_loop(&args[0], body_expr, is_until, repeat);
                }
                true
            }
            _ => false,
        }
    }

    /// Whether `e` is a call of one of the `nqp::` loop forms.
    // Cost: O(1).
    pub(super) fn is_nqp_loop_call(e: &Expr) -> bool {
        matches!(
            e,
            Expr::Call { name, args, .. }
                if matches!(args.len(), 2 | 3)
                    && crate::sym_in!(*name, "nqp::while" | "nqp::until" | "nqp::repeat_while" | "nqp::repeat_until")
        )
    }

    /// Run `f` as the compilation of a statement-root expression: a
    /// `Stmt::Expr` compiled as a statement, or as the tail of a block or
    /// routine (whose value rakudo takes from the loop forms as `Nil`, as it
    /// does for a statement). See `Compiler::expr_depth`.
    pub(super) fn with_stmt_root<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        let saved = std::mem::replace(&mut self.expr_depth, 0);
        let r = f(self);
        self.expr_depth = saved;
        r
    }

    /// Compile an operand of an `nqp::` control form, in sink position when
    /// `sunk` (so a loop form there stays a plain jump loop).
    pub(super) fn compile_nqp_operand(&mut self, e: &Expr, sunk: bool) {
        if sunk {
            self.with_stmt_root(|c| c.compile_expr(e));
        } else {
            self.compile_expr(e);
        }
    }

    /// A sunk `nqp::` loop: jumps, each body value popped, Nil at the exit.
    fn compile_nqp_sunk_loop(&mut self, cond: &Expr, body: &Expr, is_until: bool, repeat: bool) {
        // Only the condition's truth is observed (ADR-9291 D1).
        let typed = self.nqp_typed_condition(cond);
        let cond = typed.as_ref().unwrap_or(cond);
        let loop_start = self.code.ops.len();
        if repeat {
            // The post-test loops: the body runs once before the condition
            // is first evaluated.
            self.compile_nqp_operand(body, true);
            self.code.emit(OpCode::Pop);
            self.compile_expr(cond);
            if is_until {
                // `JumpIfFalse` pops the condition on both paths.
                self.code.emit(OpCode::JumpIfFalse(loop_start as i32));
            } else {
                let jump_end = self.code.emit(OpCode::JumpIfFalse(0));
                self.code.emit(OpCode::Jump(loop_start as i32));
                self.code.patch_jump(jump_end);
            }
        } else {
            self.compile_expr(cond);
            let jump_end = if is_until {
                self.code.emit(OpCode::JumpIfTrue(0))
            } else {
                self.code.emit(OpCode::JumpIfFalse(0))
            };
            self.compile_nqp_operand(body, true);
            self.code.emit(OpCode::Pop);
            self.code.emit(OpCode::Jump(loop_start as i32));
            self.code.patch_jump(jump_end);
        }
        let nil_idx = self.code.add_constant(Value::NIL);
        self.code.emit(OpCode::LoadConst(nil_idx));
    }

    /// A sunk `nqp::` loop whose body names `last` / `next` / `redo`: the same
    /// `while` / `repeat ... while` statement the parser builds for Raku source,
    /// which registers the loop for those controls. Yields Nil, as the jump loop does.
    // Cost: O(1) per iteration (the registered-loop opcodes).
    fn compile_nqp_controlled_loop(
        &mut self,
        cond: &Expr,
        body: &Expr,
        is_until: bool,
        repeat: bool,
    ) {
        let body = vec![Stmt::Expr(body.clone())];
        // Only the condition's truth is observed (ADR-9291 D1).
        let typed = self.nqp_typed_condition(cond);
        let cond = typed.as_ref().unwrap_or(cond);
        let cond = if is_until {
            Expr::Unary {
                op: TokenKind::Bang,
                expr: Box::new(cond.clone()),
                word: false,
            }
        } else {
            cond.clone()
        };
        let stmt = if repeat {
            Stmt::Loop {
                init: None,
                cond: Some(cond),
                step: None,
                body,
                repeat: true,
                label: None,
                is_until,
                is_bare_term: false,
            }
        } else {
            Stmt::While {
                cond,
                body,
                label: None,
                is_statement_modifier: false,
                is_until,
                is_bare_term: false,
            }
        };
        self.with_stmt_root(|c| c.compile_stmt(&stmt));
        let nil_idx = self.code.add_constant(Value::NIL);
        self.code.emit(OpCode::LoadConst(nil_idx));
    }

    /// An `nqp::` loop whose value is used: `gather { LOOP { take BODY } }`,
    /// the same lazy Seq a `(while ...)` expression compiles to.
    fn compile_nqp_value_loop(&mut self, cond: &Expr, body: &Expr, is_until: bool, repeat: bool) {
        let body = vec![Stmt::Take(body.clone(), crate::ast::TakeKind::LoopValue)];
        // `is_until` on the loop statements is only a marker: the parser has
        // already negated an `until` condition, so the negation is built here.
        let cond = if is_until {
            Expr::Unary {
                op: TokenKind::Bang,
                expr: Box::new(cond.clone()),
                word: false,
            }
        } else {
            cond.clone()
        };
        let inner = if repeat {
            Stmt::Loop {
                init: None,
                cond: Some(cond),
                step: None,
                body,
                repeat: true,
                label: None,
                is_until,
                is_bare_term: false,
            }
        } else {
            Stmt::While {
                cond,
                body,
                label: None,
                is_statement_modifier: false,
                is_until,
                is_bare_term: false,
            }
        };
        self.compile_loop_sequence(inner, crate::opcode::GatherMode::Loop);
    }

    /// Compile an `nqp::` VALUE op (`nqp::add_i`, `nqp::ordat`, ...) to the
    /// dedicated [`OpCode::NqpOp`], resolving WHICH op it is here rather than
    /// once per execution.
    ///
    /// `nqp::` is a reserved namespace of compiler-known primitives — no user
    /// routine can be declared there, and the ops bind no parameters — so a
    /// call site's op is a compile-time constant and its operands are plain
    /// values. The `CallFunc` this replaces re-established both per execution:
    /// it rebuilt the operand list through the generic call protocol
    /// (`|EXPR` spreading, `VarRef` unwrapping, callsite-line sanitizing,
    /// `Proxy` auto-FETCH), then stripped `nqp::` off the callee string and
    /// walked up to six chained `match op` tables to find the implementation.
    ///
    /// Returns true when the call was compiled here. Everything else falls
    /// through to the ordinary call path, which is what keeps the two shapes
    /// this deliberately does not take working, and keeps an unknown op name
    /// failing loudly:
    ///
    /// * a **named argument or a `|EXPR` spread** — no nqp op takes either,
    ///   but the operand count then is not a compile-time fact, so the general
    ///   path (which alone can spread) keeps them;
    /// * an **op name the registry does not know**, including every
    ///   `nqp::`-namespaced name that is not an op at all: `CallFunc` reaches
    ///   the same dispatch chain and raises the same `Unsupported nqp:: op`
    ///   error (`runtime/nqp_ops.rs`'s module doc explains why that guard
    ///   matters — `nqp::index` answers -1 where Raku's `index` answers Nil,
    ///   and nqp code branches on exactly that).
    ///
    /// Operands compile as ORDINARY EXPRESSIONS (`compile_expr`), not through
    /// `compile_call_arg`: that helper's job is to hand a callee's `is rw` /
    /// `\raw` parameter a container to bind, which it does by wrapping the
    /// argument in a `VarRef` — and the nqp path then unwrapped every one of
    /// them again before dispatch, because the `nqp::` layer has no notion of
    /// a Raku container (see the decontainerizing preamble of `call_nqp_op`).
    /// Building those wrappers to discard them was pure per-operand waste.
    pub(super) fn try_compile_nqp_value_op(&mut self, name: &str, args: &[Expr]) -> bool {
        if self.try_compile_nqp_storage_adopt(name, args) {
            return true;
        }
        if let Some(raw_var) = Self::bindattr_storage_rebind_target(name, args) {
            // nqp::bindattr(OBJ, T, '$!storage', $raw): the contents move into
            // OBJ's node, so `$raw` is rebound to a raw view of that node and a
            // later write through it is seen by OBJ (#12672, ADR-12666 §3.6.1).
            // Cost: O(1) more than the plain bind (one getattr and a rebind).
            if !self.try_compile_nqp_value_op_plain(name, args) {
                return false;
            }
            self.code.emit(OpCode::Pop);
            let getattr = Expr::Call {
                name: crate::symbol::Symbol::intern("nqp::getattr"),
                args: args[..3].to_vec(),
                listop: false,
            };
            self.compile_expr(&Expr::AssignExpr {
                name: raw_var,
                expr: Box::new(getattr),
                is_bind: true,
            });
            return true;
        }
        self.try_compile_nqp_value_op_plain(name, args)
    }

    /// The scalar variable a `nqp::bindattr` of a collection's storage
    /// attribute installs, when the object is a plain variable (so evaluating
    /// it twice has no effect) and the attribute a literal `$!storage` /
    /// `$!reified`.
    pub fn bindattr_storage_rebind_target(name: &str, args: &[Expr]) -> Option<String> {
        if name != "nqp::bindattr" || args.len() != 4 {
            return None;
        }
        let Expr::Literal(lit) = &args[2] else {
            return None;
        };
        let crate::ast::LitView::Str(attr) = lit.view() else {
            return None;
        };
        if !matches!(attr, "$!storage" | "$!reified") {
            return None;
        }
        if !matches!(
            &args[0],
            Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_)
        ) {
            return None;
        }
        match &args[3] {
            Expr::Var(raw)
                if !raw.is_empty() && !raw.starts_with(['*', '!', '.', '?', '^', ':']) =>
            {
                Some(raw.clone())
            }
            // The handle declared in place (`my $buf := nqp::create(...)`, as
            // JSON::Fast's `parse-array` shape is often written): the variable
            // exists once the operand ran, so it is rebound the same way
            // (ADR-12700 §3.1 -- an `IterationBuffer` is a view, which cannot
            // be re-pointed afterwards as the old instance shape was).
            Expr::DoStmt(stmt) => match stmt.as_ref() {
                crate::ast::Stmt::VarDecl {
                    name,
                    bind: Some(_),
                    ..
                } if !name.is_empty()
                    && !name.starts_with(['@', '%', '&', '*', '!', '.', '?', '^', ':']) =>
                {
                    Some(name.clone())
                }
                _ => None,
            },
            _ => None,
        }
    }

    fn try_compile_nqp_value_op_plain(&mut self, name: &str, args: &[Expr]) -> bool {
        let Some(op) = name.strip_prefix(crate::symbol::NQP_OP_PREFIX) else {
            return false;
        };
        // The parser marks a parenthesized zero-argument call (`nqp::cwd()`)
        // with a synthetic call-site pair; it is not an operand.
        let args = match args {
            [
                Expr::Binary {
                    left,
                    op: crate::token_kind::TokenKind::FatArrow,
                    ..
                },
            ] if matches!(left.as_ref(), Expr::Literal(v)
                if matches!(v.view(), crate::ast::LitView::Str(s)
                    if s == crate::parser::TEST_CALLSITE_LINE_KEY)) =>
            {
                &[]
            }
            _ => args,
        };
        if args.len() > u8::MAX as usize || args.iter().any(Self::is_named_arg_expr) {
            return false;
        }
        let Some(id) = crate::nqp_op_ids::nqp_op_id(op) else {
            return false;
        };
        if self.try_compile_nqp_typed_arith(op, args)
            || self.try_compile_nqp_attr_op(op, args)
            || self.try_compile_nqp_create(op, args)
        {
            return true;
        }
        if self.try_compile_nqp_istype_site(op, id, args) {
            return true;
        }
        if matches!(op, "usecapture" | "savecapture" | "p6argvmarray") {
            self.code.uses_capture = true;
        }
        for (i, arg) in args.iter().enumerate() {
            if ((op == "push_s" && i == 1) || (op == "bindpos_s" && i == 2))
                && let Expr::Literal(value) = arg
                && let Some(native) = crate::compile_shared::nqp_string_literal(&(value.to_value()))
            {
                let idx = self.code.add_constant(native);
                self.code.emit(OpCode::LoadConst(idx));
            } else {
                let value_only = Self::nqp_op_reads_values(op);
                self.with_call_arg_decl_slot(arg, |c| c.compile_operand(arg, value_only));
                // NQP converts a typed list op's native operand of another
                // kind at the call site (#21017, #21124).
                self.emit_nqp_native_operand_coercion(op, i, arg);
            }
            // `nqp::bindpos($list, $i, $var)` binds the variable's container
            // itself, so a later assignment to `$var` shows in the slot
            // (#12786): hand the op the shared cell, not the decontainerized
            // value.
            // `nqp::push` / `nqp::unshift` / `nqp::bindkey` store their value
            // operand as given in the same way (#17658).
            // The `_nd` ("no decont") ops look at the container itself, so
            // they too are handed the variable's shared cell.
            if (matches!(op, "bindpos" | "bindkey") && i == 2
                || matches!(op, "push" | "unshift") && i == 1
                || matches!(op, "isconcrete_nd" | "clone_nd") && i == 0)
                && let Some(cell) = self.nqp_container_operand(arg)
            {
                self.emit_wrap_var_ref(&cell);
                self.code.emit(OpCode::CaptureVarCell);
            }
        }
        self.code.emit(OpCode::NqpOp {
            id,
            arity: args.len() as u8,
        });
        true
    }

    /// The variable whose container an nqp op takes for its operand `arg`: a
    /// scalar one, the topic's included (#19997).
    // Cost: O(n), n = name length.
    fn nqp_container_operand(&self, arg: &Expr) -> Option<String> {
        self.return_rw_container_name(arg).or_else(|| {
            (Self::scalar_container_alias_name(arg) == Some("_")).then(|| "_".to_string())
        })
    }

    /// An attribute op whose name operand is a string literal compiles to
    /// [`OpCode::NqpAttrC`], carrying the name resolved (ADR-0121 D3). The
    /// literal itself is not compiled: evaluating it has no effect to keep.
    /// The object and class operands still compile in source order.
    ///
    /// A class operand that compiled to a lone `GetBareWord` is folded into
    /// the site as a [`ClassOperandSite`](crate::opcode_sites::ClassOperandSite),
    /// which remembers its resolution for one registry write generation, as
    /// TRIR's `ClassOperand` does: the attribute ops ignore the operand's
    /// value, so only its effect (resolving at all) is owed.
    fn try_compile_nqp_attr_op(&mut self, op: &str, args: &[Expr]) -> bool {
        let Some(Expr::Literal(lit)) = args.get(2) else {
            return false;
        };
        let crate::ast::LitView::Str(name) = lit.view() else {
            return false;
        };
        let Some(site) = crate::opcode_sites::NqpAttrSite::of_op(op, args.len(), name) else {
            return false;
        };
        // A Scalar's `'$!descriptor'` belongs to the container, not to the
        // value it holds: a celled `$` variable reaches the op as its
        // `ContainerRef`, as `nqp::iscont` takes its operand (ADR-20492 §5.3).
        // A plain slot holds the value itself, which has no Scalar to hook.
        // Only with the class `Scalar`: another class's `$!descriptor` is an
        // attribute of the object the variable holds.
        let of_scalar = match &args[1] {
            Expr::BareWord(class) => class == "Scalar",
            Expr::Literal(class) => matches!(class.view(),
                crate::ast::LitView::Package(c) if c == crate::sym!("Scalar")),
            _ => false,
        };
        // Its `'$!value'` is what the variable holds: read as such, and stored
        // into the variable's container with no type check
        // ([`OpCode::NqpAttrC`] with the container as its object).
        if of_scalar
            && name == "$!value"
            && let Some(cell) = self.nqp_container_operand(&args[0])
        {
            if op == "getattr" {
                let id = crate::nqp_op_ids::nqp_op_id("decont");
                self.compile_expr(&args[0]);
                if let Some(id) = id {
                    self.code.emit(OpCode::NqpOp { id, arity: 1 });
                }
                return true;
            }
            self.compile_expr(&args[0]);
            self.emit_wrap_var_ref(&cell);
            self.code.emit(OpCode::CaptureVarCell);
        } else if name == "$!descriptor"
            && of_scalar
            && let Expr::Var(var) = &args[0]
            && let Some(&slot) = self.local_map.get(var.as_str())
        {
            self.code.emit(OpCode::GetLocalRaw(slot));
        } else {
            self.compile_expr(&args[0]);
        }
        let before = self.code.ops.len();
        self.compile_expr(&args[1]);
        let class = self
            .take_lone_bareword(before)
            .map(crate::opcode_sites::ClassOperandSite::new);
        if let Some(val) = args.get(3) {
            self.compile_expr(val);
        }
        self.code.emit(OpCode::NqpAttrC(Box::new(
            crate::opcode_sites::NqpAttrCSite { site, class },
        )));
        true
    }

    /// `nqp::create(Bareword)` compiles to [`OpCode::NqpCreateC`]: the
    /// bareword is resolved by the site, which remembers a type object named
    /// by its own spelling for one registry write generation, as TRIR's
    /// `ClassOperand` term does. Any other operand compiles to the generic
    /// [`OpCode::NqpOp`].
    fn try_compile_nqp_create(&mut self, op: &str, args: &[Expr]) -> bool {
        if op != "create" || args.len() != 1 {
            return false;
        }
        let before = self.code.ops.len();
        self.compile_expr(&args[0]);
        match self.take_lone_bareword(before) {
            Some(sym) => self.code.emit(OpCode::NqpCreateC(Box::new(
                crate::opcode_sites::ClassOperandSite::term(sym),
            ))),
            None => self.code.emit(OpCode::NqpOp {
                id: crate::nqp_op_ids::nqp_op_id(op).expect("create is an nqp op"),
                arity: 1,
            }),
        };
        true
    }

    /// When the ops emitted since `before` are exactly one `GetBareWord` of a
    /// name (not a no-paren `nqp::` term, which is an op call), pop it and
    /// answer the name.
    fn take_lone_bareword(&mut self, before: usize) -> Option<crate::symbol::Symbol> {
        let sym = match self.code.ops.get(before..) {
            Some([OpCode::GetBareWord(idx, _)]) => {
                match self.code.constants[*idx as usize].view() {
                    crate::value::ValueView::Str(s) if !s.starts_with("nqp::") => {
                        crate::symbol::Symbol::intern(&s)
                    }
                    _ => return None,
                }
            }
            _ => return None,
        };
        // `op_lines` runs parallel to `ops`. Nothing jumps to the popped op:
        // it was the whole of the operand, emitted just now.
        self.code.ops.pop();
        self.code.op_lines.pop();
        Some(sym)
    }
}
