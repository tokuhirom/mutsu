//! The scope walk itself (see the parent module): a [`VisitMut`] that opens a
//! scope at every lexical boundary and records references and declarations
//! in source order. It also numbers anonymous callable declarations and
//! marks initializers that see their own declaration.

use super::rebind::{Rebind, param_rebinds, rw_param_rebinds};
use super::redeclared::RoutineKind;
use super::signature::undefined_param_keys;
use super::{Ctx, Scope, ScopeKind, decl_key, dynamic_key, ref_key, walk_list, walk_var_decl};
use crate::ast::parsed::{ParsedBlock, ParsedExpr, ParsedStmt};
use crate::ast::var_marks::Redeclares;
use crate::ast::{
    AssignOp, Expr, ParamDef, PhaserKind, ReadonlyKind, RoutineDeclarator, Stmt, SubScope,
};
use crate::ast_visit::{
    VisitMut, walk_expr_mut, walk_param_mut, walk_regex_node_mut, walk_stmt_mut,
};
use crate::regex_tree::{QuantifierKind, RegexExtension, RegexNode};

impl Ctx {
    /// Runs `f` in a fresh nested scope seeded with the declared names
    /// `seeds`.
    fn scoped(&mut self, seeds: Vec<String>, f: impl FnOnce(&mut Ctx)) {
        let id = self.next_scope_id;
        self.next_scope_id += 1;
        let mut scope = Scope::new(id);
        scope.within = self.statement.is_some().then_some(self.statement.from);
        self.scopes.push(scope);
        for key in seeds {
            self.seed(key);
        }
        f(self);
        self.close_scope(id);
        self.settle_multis();
        self.scopes.pop();
    }

    /// Runs `f` in the scope of a block that takes its topic as `$_`.
    fn topic_scoped(&mut self, f: impl FnOnce(&mut Ctx)) {
        self.scoped(Vec::new(), |c| {
            c.imply_topic();
            f(c);
        });
    }

    /// Visits the body of `block` in its own scope; `topic` when it takes `$_`
    /// unless its parameters say otherwise.
    fn visit_block(&mut self, block: &mut ParsedBlock, topic: bool) {
        self.scoped(Vec::new(), |c| {
            c.imply_block_names(&block.params, topic);
            c.visit_stmts_mut(&mut block.body);
        });
    }

    /// Visits a `loop` or `repeat`. The header's declarations live in a scope
    /// around the body's: `repeat { my $x } while $x` reads the enclosing `$x`.
    fn visit_loop(
        &mut self,
        init: &mut Option<Box<Stmt>>,
        cond: &mut Option<Expr>,
        step: &mut Option<Expr>,
        body: &mut Vec<Stmt>,
    ) {
        self.scoped(Vec::new(), |c| {
            if let Some(scope) = c.scopes.last_mut() {
                scope.kind = ScopeKind::Header;
            }
            if let Some(init) = init {
                c.visit_stmt_mut(init);
            }
            for header in cond.iter_mut().chain(step) {
                c.visit_expr_mut(header);
            }
            c.scoped(Vec::new(), |c| c.visit_stmts_mut(body));
        });
    }

    /// Visits `my ($a, $b)».=new`: the operand and the expansion repeat the
    /// target, which declares its names once.
    fn visit_declaring_compound(&mut self, target: &mut Expr, rhs: &mut Expr, expanded: &mut Expr) {
        self.visit_expr_mut(target);
        let outside = std::mem::replace(&mut self.repeats_declaration, true);
        self.visit_expr_mut(rhs);
        self.visit_expr_mut(expanded);
        self.repeats_declaration = outside;
    }

    /// Runs `f` inside the body of a `BEGIN`.
    fn in_begin(&mut self, f: impl FnOnce(&mut Ctx)) {
        let outer = std::mem::replace(&mut self.in_begin, true);
        f(self);
        self.in_begin = outer;
    }

    /// Registers a read of the variable `sigil` + `name`.
    fn reference_var(&mut self, sigil: char, name: &str) {
        if let Some(k) = ref_key(sigil, name) {
            self.reference(k);
        } else if let Some(k) = dynamic_key(sigil, name) {
            self.reference_dynamic(&k);
        }
    }

    /// Registers a write through the declared-form name `name` (`"y"`, `"@a"`).
    fn reference_decl_name(&mut self, name: &str) {
        if let Some(k) = decl_key(name) {
            self.reference(k);
        }
    }

    /// Registers the reads of a `qq` source text kept as a string (the
    /// replacement of a quote-form `s///`), in the current scope. The text is
    /// parsed the way the runtime parses it; the parse only feeds this check.
    fn read_qq_text(&mut self, text: &str) {
        if text.is_empty() {
            return;
        }
        // A text the `qq` grammar rejects is reported where it runs; it reads nothing here.
        let Ok(expr) = crate::parse_dispatch::parse_qq_interpolation(text) else {
            return;
        };
        let mut parsed = vec![Stmt::Expr(expr)];
        self.visit_stmts_mut(&mut parsed);
    }
}

impl VisitMut for Ctx {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        walk_list(body, self);
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        // A `for` a `.AST` parse keeps in its RakuAST shape is that loop.
        let stmt = stmt.peel_parsed_mut();
        self.check_redeclared_label(stmt);
        self.note_declared_names(stmt);
        self.note_own_exports(stmt);
        match stmt {
            Stmt::SetLine(n, span) => {
                self.reach_line(*n);
                self.line = *n;
                self.statement = *span;
                if let Some(scope) = self.scopes.last_mut()
                    && scope.first_statement.is_none()
                    && span.is_some()
                {
                    scope.first_statement = Some(span.from);
                }
            }
            Stmt::VarDecl { .. } => walk_var_decl(stmt, true, self),
            Stmt::Use { module, .. } | Stmt::Need { module, .. } | Stmt::Import { module, .. } => {
                self.note_import(module);
                self.note_imported_names(stmt);
                walk_stmt_mut(self, stmt);
            }
            // Writes read the binding they write to: `temp $y`, `$y = ...`.
            Stmt::Assign {
                name,
                op: AssignOp::Bind,
                expr,
                target_is_sigilless,
            } => {
                let key = name.clone();
                // What a `BEGIN` that already ran left in a variable is bound
                // to it by its replay, a parameter included.
                let replayed = self.in_begin && matches!(expr, Expr::Literal(_) | Expr::Host(_));
                // `given 3 -> $_ { ... }` binds the block's own `$_`.
                let own_topic = crate::ast::var_marks::is_pointy_topic_value(expr)
                    || crate::ast::var_marks::is_hidden_topic_parameter(expr);
                if !replayed && !own_topic {
                    self.check_rebind(&key, *target_is_sigilless);
                }
                self.reference_decl_name(&key);
                walk_stmt_mut(self, stmt);
            }
            // The parameter of a `given`-style block, bound just before.
            Stmt::MarkReadonly(name, ReadonlyKind::Alias) => {
                self.note_rebind(name, false, Rebind::Parameter);
            }
            Stmt::Assign {
                name,
                op: AssignOp::Assign,
                expr,
                target_is_sigilless: false,
            } => {
                let key = name.clone();
                self.check_assigned_literal(&key, expr);
                self.reference_decl_name(&key);
                walk_stmt_mut(self, stmt);
            }
            Stmt::Assign { name, .. }
            | Stmt::Let { name, .. }
            | Stmt::TempMethodAssign { var_name: name, .. } => {
                let key = name.clone();
                self.reference_decl_name(&key);
                walk_stmt_mut(self, stmt);
            }
            // Routine boundaries: a fresh scope seeded with the parameters,
            // whose defaults and `where` clauses are in that scope. Closures
            // still see outer lexicals, so this is a normal nested scope.
            Stmt::SubDecl {
                name,
                params,
                param_defs,
                name_expr,
                multi: family,
                body,
                spans,
                ..
            } => {
                let (name, family) = (name.resolve(), *family);
                let written = spans.as_ref().map(|spans| spans.name);
                let site = written.filter(|site| site.is_some() && name_expr.is_none());
                let kind = RoutineKind::of(family, crate::ast::stub::is_stub_body(body));
                self.note_routine(&name);
                let seeds = undefined_param_keys(params, param_defs);
                let rebinds = param_rebinds(param_defs.iter());
                // `supersede sub` replaces the routine on purpose.
                let exempt = matches!(
                    stmt,
                    Stmt::SubDecl {
                        scope: SubScope::Anon,
                        ..
                    } | Stmt::SubDecl {
                        supersede: true,
                        ..
                    }
                );
                if family
                    && written.is_some()
                    && matches!(
                        stmt,
                        Stmt::SubDecl {
                            scope: SubScope::Our,
                            ..
                        }
                    )
                {
                    self.check_our_multi(&name);
                }
                if !exempt {
                    self.check_redeclared_routine(&name, kind, site);
                    match family {
                        true => self.note_multi(stmt),
                        false => self.note_family_head(&name, false),
                    }
                }
                self.scoped(seeds, |c| {
                    c.imply_routine_names();
                    c.note_params(rebinds);
                    walk_stmt_mut(c, stmt)
                });
            }
            Stmt::ProtoDecl {
                name,
                params,
                param_defs,
                spans,
                is_method,
                ..
            } => {
                let name = name.resolve();
                let site = spans.as_ref().map(|spans| spans.name);
                let site = site.filter(|site| site.is_some());
                self.note_routine(&name);
                if !*is_method {
                    self.check_redeclared_routine(&name, RoutineKind::Proto, site);
                }
                self.note_family_head(&name, true);
                let seeds = undefined_param_keys(params, param_defs);
                let rebinds = param_rebinds(param_defs.iter());
                self.scoped(seeds, |c| {
                    c.imply_routine_names();
                    c.note_params(rebinds);
                    walk_stmt_mut(c, stmt)
                });
            }
            Stmt::MethodDecl {
                name,
                name_expr,
                is_my,
                is_our,
                params,
                param_defs,
                multi: family,
                body,
                spans,
                ..
            } => {
                let name = name.resolve();
                let site = spans.as_ref().map(|spans| spans.name);
                if *is_my {
                    self.note_routine(&name);
                }
                if (*is_my || *is_our)
                    && name_expr.is_none()
                    && !crate::ast::stub::is_stub_body(body)
                {
                    self.check_redeclared_method(&name, *family, *is_my, site);
                }
                let seeds = undefined_param_keys(params, param_defs);
                let rebinds = param_rebinds(param_defs.iter());
                self.scoped(seeds, |c| {
                    c.imply_routine_names();
                    c.mark_kind(ScopeKind::Method);
                    c.note_params(rebinds);
                    walk_stmt_mut(c, stmt)
                });
            }
            // The supply is evaluated outside the block; the block's
            // parameters are its own lexicals.
            Stmt::Whenever {
                supply,
                params,
                param_defs,
                body,
            } => {
                self.visit_expr_mut(supply);
                let seeds = undefined_param_keys(params, param_defs);
                self.scoped(seeds, |c| {
                    c.note_params(param_rebinds(param_defs.iter()));
                    for p in param_defs.iter_mut() {
                        c.visit_param_mut(p);
                    }
                    c.visit_stmts_mut(body);
                });
            }
            Stmt::Phaser {
                kind: PhaserKind::Begin,
                ..
            } => self.in_begin(|c| c.topic_scoped(|c| walk_stmt_mut(c, stmt))),
            // `:($p) := …` may name a parameter of the routine around it.
            crate::ast::sequence!(stmts) if crate::ast::signature_bind::is_expansion(stmts) => {
                let outer = std::mem::replace(&mut self.in_signature_bind, true);
                walk_stmt_mut(self, stmt);
                self.in_signature_bind = outer;
            }
            Stmt::DeclCompoundGroup(_) => {
                walk_stmt_mut(self, stmt);
                if let Stmt::DeclCompoundGroup(parts) = stmt
                    && let Some(Stmt::VarDecl { marks, .. }) = parts.first()
                    && marks.redeclares == Redeclares::Parameter
                {
                    crate::ast::decl_compound_assign::assign_when_taken(parts);
                }
            }
            Stmt::TokenDecl {
                name,
                is_my,
                multi,
                param_defs,
                ..
            }
            | Stmt::RuleDecl {
                name,
                is_my,
                multi,
                param_defs,
                ..
            } => {
                if *is_my {
                    let name = name.resolve();
                    self.note_routine(&name);
                    let site = Some(self.statement).filter(|site| site.is_some());
                    let kind = RoutineKind::of(*multi, false);
                    self.check_redeclared_routine(&name, kind, site);
                }
                let rebinds = param_rebinds(param_defs.iter());
                self.scoped(Vec::new(), |c| {
                    c.imply_routine_names();
                    c.note_params(rebinds);
                    walk_stmt_mut(c, stmt)
                });
            }
            Stmt::RoleDecl {
                name,
                type_param_defs,
                ..
            } => {
                self.note_type(&name.resolve());
                self.note_multi_type(&name.resolve(), true);
                let rebinds = param_rebinds(type_param_defs.iter());
                self.check_redeclared_type(stmt);
                self.in_package(stmt, |c, stmt| {
                    c.topic_scoped(|c| {
                        c.note_params(rebinds);
                        walk_stmt_mut(c, stmt)
                    })
                });
            }
            Stmt::ClassDecl { name, .. } | Stmt::Package { name, .. } => {
                self.note_type(&name.resolve());
                self.note_multi_type(&name.resolve(), true);
                self.check_redeclared_type(stmt);
                self.in_package(stmt, |c, stmt| c.topic_scoped(|c| walk_stmt_mut(c, stmt)));
            }
            // An attribute's default is a thunk with its own scope (rakudo
            // accepts `has $.a = $y; my $y`).
            Stmt::HasDecl { .. } => {
                self.check_attribute_literal(stmt);
                self.check_code_attribute_default(stmt);
                if !self.check_native_attribute_default(stmt) {
                    self.check_attribute_default(stmt);
                }
                self.imply_bare_attribute(stmt);
                // The argument of `is default(EXPR)` is evaluated in the
                // class's own scope. It also stands in for an initializer that
                // was not written: the program has one `EXPR`.
                let Stmt::HasDecl {
                    default,
                    is_default,
                    ..
                } = &mut *stmt
                else {
                    return;
                };
                let mut trait_arg = is_default.take();
                let stands_in = trait_arg.as_ref().is_some_and(|arg| {
                    default
                        .as_ref()
                        .is_some_and(|init| format!("{init:?}") == format!("{arg:?}"))
                });
                let copy = if stands_in { default.take() } else { None };
                if let Some(arg) = &mut trait_arg {
                    self.visit_expr_mut(arg);
                }
                self.topic_scoped(|c| walk_stmt_mut(c, stmt));
                if let Stmt::HasDecl {
                    default,
                    is_default,
                    ..
                } = stmt
                {
                    *is_default = trait_arg;
                    if stands_in {
                        *default = copy;
                    }
                }
            }
            // What a phaser without a block declares is the scope's around it.
            Stmt::Phaser {
                kind: PhaserKind::First | PhaserKind::Post,
                bare: true,
                body,
                ..
            } if body.first().is_some_and(|stmt| match stmt {
                Stmt::VarDecl { .. } | Stmt::SubDecl { .. } | Stmt::DestructureGroup(_) => true,
                Stmt::Ast(node) => matches!(node.as_ref(), ParsedStmt::SignatureDecl(_)),
                _ => false,
            }) =>
            {
                walk_stmt_mut(self, stmt)
            }
            // Bodies that open a new lexical scope but preserve outer
            // visibility.
            Stmt::Phaser { .. }
            | Stmt::PackageRuntimeBody { .. }
            | Stmt::AugmentClass { .. }
            | Stmt::Block(_)
            | Stmt::Default(_)
            | Stmt::Catch(_)
            | Stmt::Control(_)
            | Stmt::React { .. } => self.topic_scoped(|c| walk_stmt_mut(c, stmt)),
            Stmt::SubsetDecl { name, .. } => {
                self.note_type(&name.resolve());
                self.note_multi_type(&name.resolve(), false);
                self.check_redeclared_type(stmt);
                walk_stmt_mut(self, stmt);
            }
            Stmt::EnumDecl { name, variants, .. } => {
                self.note_type(&name.resolve());
                self.note_multi_type(&name.resolve(), true);
                for (key, _) in variants.iter() {
                    self.note_rebind(key, true, Rebind::Term);
                }
                self.check_redeclared_type(stmt);
                walk_stmt_mut(self, stmt);
            }
            Stmt::Loop {
                init,
                cond,
                step,
                body,
                ..
            } => self.visit_loop(init, cond, step, body),
            Stmt::Given {
                topic: cond, body, ..
            } => {
                self.visit_expr_mut(cond);
                self.topic_scoped(|c| c.visit_stmts_mut(body));
            }
            Stmt::When { cond, body, .. } | Stmt::While { cond, body, .. } => {
                self.visit_expr_mut(cond);
                self.scoped(Vec::new(), |c| c.visit_stmts_mut(body));
            }
            // A conditional kept in its RakuAST shape (ADR-10723 Stage 2):
            // each clause's block is a scope of its own.
            // A statement modifier introduces no scope of its own.
            Stmt::Ast(node)
                if matches!(node.as_ref(), crate::ast::parsed::ParsedStmt::Modified(_)) =>
            {
                crate::ast_visit::walk_parsed_mut(self, node)
            }
            Stmt::Ast(node) => {
                use crate::ast::parsed::ParsedStmt;
                match node.as_mut() {
                    ParsedStmt::Conditional(c) => {
                        self.visit_expr_mut(&mut c.condition);
                        self.visit_block(&mut c.then, false);
                        for clause in &mut c.clauses {
                            self.visit_expr_mut(&mut clause.condition);
                            self.visit_block(&mut clause.then, false);
                        }
                        if let Some(block) = &mut c.else_block {
                            self.visit_block(block, false);
                        }
                    }
                    ParsedStmt::Given { topic: e, block }
                    | ParsedStmt::When {
                        condition: e,
                        block,
                    } => {
                        self.visit_expr_mut(e);
                        self.visit_block(block, true);
                    }
                    ParsedStmt::WhileLoop(w) => {
                        self.visit_expr_mut(&mut w.condition);
                        self.visit_block(&mut w.block, false);
                    }
                    ParsedStmt::Default(block) | ParsedStmt::BareBlock(block) => {
                        self.visit_block(block, true);
                    }
                    ParsedStmt::Loop(l) => {
                        let body = &mut l.block.body;
                        self.visit_loop(&mut l.init, &mut l.condition, &mut l.step, body);
                    }
                    ParsedStmt::For { .. } | ParsedStmt::BindDecl(_) => {
                        unreachable!("peeled above")
                    }
                    ParsedStmt::SigillessDecl(decl) => {
                        self.note_name(&decl.name, decl.is_our);
                        crate::ast_visit::walk_parsed_mut(self, node)
                    }
                    ParsedStmt::DoesDecl { .. } => crate::ast_visit::walk_parsed_mut(self, node),
                    ParsedStmt::SignatureDecl(group) => {
                        self.number_anonymous_group(group);
                        self.check_redeclared_group(group);
                        crate::ast_visit::walk_parsed_mut(self, node)
                    }
                    // `my Int $x .= new`
                    ParsedStmt::MethodAssignDecl(form) => {
                        let expanded = crate::ast::method_assign_decl::expanded_declaration(form);
                        if let Some(declaration) = expanded.first() {
                            self.check_redeclared_variable(declaration);
                        }
                        crate::ast_visit::walk_parsed_mut(self, node)
                    }
                    ParsedStmt::DeclTail { .. }
                    | ParsedStmt::DeclCompound { .. }
                    | ParsedStmt::PackageHeader { .. }
                    | ParsedStmt::TempDecl(_)
                    | ParsedStmt::CommaDecls(_)
                    | ParsedStmt::AttributeGroup { .. }
                    | ParsedStmt::AttributeColonArglist(_)
                    | ParsedStmt::SignatureBind { .. }
                    | ParsedStmt::Temporize(_)
                    | ParsedStmt::DoneValue(_)
                    | ParsedStmt::InlineProtoUse { .. }
                    | ParsedStmt::TypeArgDecl { .. }
                    | ParsedStmt::CallAssignList { .. }
                    | ParsedStmt::RoutineTraits(_)
                    | ParsedStmt::Lowered { .. }
                    | ParsedStmt::ImmediateCall { .. } => {
                        crate::ast_visit::walk_parsed_mut(self, node)
                    }
                    ParsedStmt::WillDecl { decl, phasers, .. } => {
                        // The declaration runs in the enclosing scope.
                        super::walk_list(std::slice::from_mut(decl.as_mut()), self);
                        for (_, body) in phasers {
                            self.scoped(Vec::new(), |v| v.visit_stmts_mut(body));
                        }
                    }
                    ParsedStmt::Modified(_) => unreachable!("handled by the arm above"),
                }
            }
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var,
                ..
            } => {
                self.visit_expr_mut(cond);
                let bound = binding_var.as_deref();
                self.scoped(Vec::new(), |c| {
                    if let Some(name) = bound {
                        c.note_block_param(name);
                    }
                    c.visit_stmts_mut(then_branch)
                });
                // An `elsif` is a lone nested `If` inside `else_branch`; what
                // its condition declares belongs to the scope around the `if`.
                if matches!(else_branch.as_slice(), [Stmt::If { .. }]) {
                    self.visit_stmts_mut(else_branch);
                } else {
                    self.scoped(Vec::new(), |c| c.visit_stmts_mut(else_branch));
                }
            }
            Stmt::For {
                iterable,
                param,
                param_def,
                params,
                params_def,
                rw_block,
                body,
                ..
            } => {
                self.visit_expr_mut(iterable);
                let names = params.iter().chain(param.iter());
                let defined = param_def.iter().chain(params_def.iter());
                let mut names = names.chain(defined.map(|def| &def.name));
                let topic = !names.any(|name| decl_key(name).is_some());
                let mut seeds = undefined_param_keys(params, params_def);
                if param_def.is_none() {
                    seeds.extend(param.iter().filter_map(|name| decl_key(name)));
                }
                self.scoped(seeds, |c| {
                    if topic {
                        c.imply_topic();
                    }
                    if !topic {
                        c.mark_kind(ScopeKind::Pointy);
                    }
                    let defs = param_def.iter().chain(params_def.iter());
                    c.note_params(match *rw_block {
                        true => rw_param_rebinds(defs),
                        false => param_rebinds(defs),
                    });
                    if let Some(p) = param_def.as_mut() {
                        c.visit_param_mut(p);
                    }
                    for p in params_def.iter_mut() {
                        c.visit_param_mut(p);
                    }
                    c.visit_stmts_mut(body);
                });
            }
            // A `SyntheticBlock` (e.g. the lowering of `my ($a, $b) = ...`)
            // declares into the enclosing scope, as does everything else.
            _ => walk_stmt_mut(self, stmt),
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        match expr {
            Expr::Var(n) => {
                self.note_placeholder('$', n);
                self.reference_var('$', n);
            }
            // The body binds where the heredoc starts, here; whether it means
            // the same where it is written is settled once the walk gets there.
            Expr::HeredocInterpolation(content, closes, body) => {
                self.start_heredoc(content, *closes, body.as_deref())
            }
            Expr::ArrayVar(n) => {
                self.note_placeholder('@', n);
                self.reference_var('@', n);
            }
            Expr::HashVar(n) => {
                self.note_placeholder('%', n);
                self.reference_var('%', n);
            }
            Expr::CodeVar(n) => {
                self.note_placeholder('&', n);
                if let Some(key) = ref_key('&', n) {
                    self.note_signature_read(&key);
                }
                self.reference_code(n);
                self.reference_routine(n, true);
            }
            Expr::Call { name, .. } | Expr::UserRoutineCall { name, .. } => {
                name.with_str(|n| self.reference_routine(n, false));
                walk_expr_mut(self, expr);
            }
            Expr::AssignExpr {
                name,
                is_bind,
                expr: value,
            } => {
                let key = name.clone();
                if *is_bind {
                    self.check_rebind(&key, false);
                } else {
                    self.check_assigned_literal(&key, value);
                }
                self.reference_decl_name(&key);
                walk_expr_mut(self, expr);
            }
            Expr::CompoundAssign {
                target,
                rhs,
                expanded,
                ..
            } if matches!(target.as_ref(), Expr::DoStmt(_)) => {
                self.visit_declaring_compound(target, rhs, expanded);
            }
            // `$x = 4.5` as the parser wrote it down.
            Expr::Ast(node) => {
                if let ParsedExpr::Assign(assign) = node.as_ref()
                    && let Expr::Var(name) = &assign.target
                {
                    self.check_assigned_literal(name, &assign.source);
                }
                match matches!(node.as_ref(), ParsedExpr::Supply(_)) {
                    true => self.topic_scoped(|c| walk_expr_mut(c, expr)),
                    false => walk_expr_mut(self, expr),
                }
            }
            // The replacement of a quote-form `s/pat/repl/` is kept as `qq`
            // source text, parsed again where the substitution runs, so its
            // variable reads are not in the tree. Read them from a parse of
            // the same text, in this scope (rakudo counts `s/a/$y/; my $y` as
            // a reference of the outer `$y`).
            Expr::Subst {
                replacement,
                replacement_thunk: None,
                ..
            }
            | Expr::NonDestructiveSubst {
                replacement,
                replacement_thunk: None,
                ..
            } => {
                self.read_qq_text(replacement);
                walk_expr_mut(self, expr);
            }
            Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                ..
            } => self.in_begin(|c| c.topic_scoped(|c| walk_expr_mut(c, expr))),
            // A desugaring's block: a placeholder in it is the enclosing
            // block's.
            // The statements of `$( ... )` stand in the scope around it.
            Expr::Contextualizer { inner, .. }
                if matches!(
                    inner.as_ref(),
                    Expr::DoBlock {
                        origin: crate::ast::DoBlockOrigin::Desugar,
                        ..
                    }
                ) =>
            {
                if let Expr::DoBlock { body, .. } = inner.as_mut() {
                    self.visit_stmts_mut(body);
                }
            }
            Expr::DoBlock {
                origin: crate::ast::DoBlockOrigin::Desugar,
                ..
            } => self.topic_scoped(|c| {
                c.mark_kind(ScopeKind::Transparent);
                walk_expr_mut(c, expr)
            }),
            // Body-bearing expressions open a new nested lexical scope.
            Expr::Block(_)
            | Expr::Gather(_)
            | Expr::DoBlock { .. }
            | Expr::Once { .. }
            | Expr::PhaserExpr { .. }
            | Expr::AnonSub { is_block: true, .. } => self.topic_scoped(|c| walk_expr_mut(c, expr)),
            Expr::AnonSub { .. } => self.topic_scoped(|c| {
                c.mark_kind(ScopeKind::Sub);
                walk_expr_mut(c, expr)
            }),
            Expr::AnonSubParams {
                params,
                param_defs,
                declarator,
                is_whatever_code,
                ..
            } => {
                let transparent = *is_whatever_code;
                let seeds = undefined_param_keys(params, param_defs);
                let rebinds = param_rebinds(param_defs.iter());
                let routine = declarator.is_routine();
                let method = matches!(
                    declarator,
                    RoutineDeclarator::Method | RoutineDeclarator::Submethod
                );
                self.scoped(seeds, |c| {
                    c.mark_kind(match transparent {
                        true => ScopeKind::Transparent,
                        false => ScopeKind::Pointy,
                    });
                    if routine {
                        c.imply_routine_names();
                    }
                    if method {
                        c.mark_kind(ScopeKind::Method);
                    }
                    c.note_params(rebinds);
                    walk_expr_mut(c, expr)
                });
            }
            Expr::Lambda {
                param,
                param_sigilless,
                is_whatever_code,
                ..
            } => {
                let transparent = *is_whatever_code;
                let seeds = decl_key(param).into_iter().collect();
                let (param, sigilless) = (param.clone(), *param_sigilless);
                self.scoped(seeds, |c| {
                    c.mark_kind(match transparent {
                        true => ScopeKind::Transparent,
                        false => ScopeKind::Pointy,
                    });
                    if sigilless {
                        c.note_rebind(&param, true, Rebind::Term);
                    } else {
                        c.note_block_param(&param);
                    }
                    walk_expr_mut(c, expr)
                });
            }
            Expr::Try { body, catch } => {
                self.topic_scoped(|c| c.visit_stmts_mut(body));
                if let Some(catch) = catch {
                    self.topic_scoped(|c| c.visit_stmts_mut(catch));
                }
            }
            // `do STMT` shares the enclosing scope (`do my $x = 5` declares
            // here), and an un-expanded WhateverCurry introduces no names of
            // its own yet (ADR-0033), so both are walked transparently, like
            // every other same-scope compound expression.
            _ => walk_expr_mut(self, expr),
        }
    }

    fn visit_param_mut(&mut self, param: &mut ParamDef) {
        self.check_item_trait(param);
        // A code parameter's signature (`&c:(Int $ = $y)`) is a type
        // constraint that is never run, so its defaults read nothing
        // (rakudo accepts `sub f(&c:(Int $ = $y)) { my $y }`).
        let code_signature = param.code_signature.take();
        self.declare_param(param);
        let default = self.visit_destructured_default(param);
        self.at_param(|c| walk_param_mut(c, param));
        if default.is_some() {
            param.default = default;
        }
        param.code_signature = code_signature;
    }

    fn visit_regex_node_mut(&mut self, node: &mut RegexNode) {
        match node {
            // A regex code block is a nested code object.
            RegexNode::CodeAssertion { .. }
            | RegexNode::CodeBlock { .. }
            | RegexNode::InterpolatedBlock { .. } => {
                self.scoped(Vec::new(), |c| walk_regex_node_mut(c, node))
            }
            // So is the block that computes a quantifier (`a ** {$n}`).
            RegexNode::Quantified { atom, quantifier } => {
                self.visit_regex_node_mut(atom);
                if let QuantifierKind::Block(code) = &mut quantifier.kind {
                    self.scoped(Vec::new(), |c| c.visit_stmts_mut(&mut code.body));
                }
                if let Some(separator) = &mut quantifier.separator {
                    self.visit_regex_node_mut(&mut separator.node);
                }
            }
            RegexNode::Extension(RegexExtension::Placeholder { name, .. }) => {
                self.note_placeholder('$', &format!("^{name}"));
            }
            RegexNode::Interpolation { name, .. } => {
                self.note_placeholder('$', name);
                self.reference_var('$', name);
            }
            RegexNode::ArrayInterpolation { name, .. }
            | RegexNode::ArrayLookaround { name, .. } => {
                self.note_placeholder('@', name);
                self.reference_var('@', name);
            }
            RegexNode::RegexValueInterpolation { name, sigil, .. } => {
                self.note_placeholder(*sigil, name);
                self.reference_var(*sigil, name);
            }
            _ => walk_regex_node_mut(self, node),
        }
    }
}
