//! Statement dispatch for the nested BEGIN lift.

use super::cell_ast::slot_read;
use super::walk::AttributeBegins;
use super::{Edit, Frame, Walker, next_slot};
use crate::ast::{Expr, ParamDef, PhaserKind, Stmt};
use crate::ast_visit::{VisitMut, walk_stmt_mut};

impl Walker<'_> {
    /// Record that the phaser statement at `index` was lifted out: it leaves
    /// its scope, or, when it ends the scope, stands for its value there.
    fn edit_lifted(&mut self, index: usize, slot: Option<String>) {
        let edit = match slot {
            Some(slot) => Edit::Replace(Box::new(Stmt::Expr(slot_read(slot)))),
            None => Edit::Remove,
        };
        self.current_frame().edits.push((index, edit));
    }

    /// `loc` is the statement's index in the list being walked and whether it
    /// is that list's last statement, or `None` for a statement embedded in an
    /// expression.
    // ast-walkers: allow -- rewrites in place and keeps a frame per scope;
    // every other variant goes on through `walk_stmt_mut`.
    pub(super) fn walk_stmt(&mut self, stmt: &mut Stmt, loc: Option<(usize, bool)>) {
        match stmt {
            Stmt::SetLine(..) => self.line = Some(stmt.clone()),
            Stmt::Phaser {
                kind: PhaserKind::Begin,
                body,
                scope,
                ..
            } => {
                let (Some((index, is_tail)), false) = (loc, self.frames.is_empty()) else {
                    return;
                };
                // The block it was written in, kept whether it is lifted or
                // not: a BEGIN-time `$*R.current-scope` answers it (#17515).
                *scope = self.current_scope_id();
                self.begin_scope = *scope;
                // A BEGIN that ends its block is the block's value. The value
                // of a type's body is not observable.
                let is_tail = is_tail && !self.directly_in_package();
                let slot = is_tail.then(|| next_slot(crate::anon_names::BEGIN_VALUE_SLOT_PREFIX));
                let lifted = self.lift(body, slot.as_deref(), &PhaserKind::Begin);
                self.begin_scope = 0;
                if lifted {
                    self.keep_routine_store(body);
                    self.edit_lifted(index, slot);
                }
            }
            // An `augment` is applied at BEGIN time (#20975): lifted like a
            // BEGIN block, as the declaration itself.
            Stmt::AugmentClass { .. } => {
                let (Some((index, _)), false) = (loc, self.frames.is_empty()) else {
                    if !self.frames.is_empty() {
                        self.block_current_frame();
                    }
                    return;
                };
                let body = [stmt.clone()];
                // Its methods close over the run-time frame of the code around
                // it: one that reads a lexical of an enclosing scope stays in
                // place, where that frame exists (#19795).
                let reads_inner_lexical = super::Scan::of(&body)
                    .free()
                    .iter()
                    .any(|sym| self.find_binding(sym.as_str(), None).is_some());
                self.lifting_declaration = true;
                let lifted =
                    !reads_inner_lexical && self.lift(&body, None, &PhaserKind::Begin);
                self.lifting_declaration = false;
                if lifted {
                    self.edit_lifted(index, None);
                } else {
                    // One that stays in place keeps a later BEGIN of its scope
                    // behind it, as before.
                    self.block_current_frame();
                }
            }
            // An INIT or CHECK that reads a lexical of the scope it is written
            // in is lifted to the unit's own sequence of them (#10562).
            Stmt::Phaser {
                kind: kind @ (PhaserKind::Init | PhaserKind::Check),
                body,
                ..
            } => {
                if let Some((index, is_tail)) = loc {
                    // The value of a type's body is not observable.
                    let is_tail = is_tail && !self.directly_in_package();
                    let slot = is_tail.then(|| next_slot("__init_value_"));
                    if self.lift(body, slot.as_deref(), &kind.clone()) {
                        self.edit_lifted(index, slot);
                        return;
                    }
                }
                walk_stmt_mut(self, stmt);
            }
            Stmt::VarDecl {
                name: var_name,
                type_constraint,
                expr,
                custom_traits,
                constant,
                where_constraint,
                bind,
                marks,
                ..
            } => {
                // A constant the parse computed is the `BEGIN` of the unit
                // bindings it left and its value (ADR-20414): it lifts as a
                // value-form `BEGIN`, so the bindings run at BEGIN time,
                // before the scope's own run-time statements.
                if constant.is_some()
                    && !self.in_package()
                    && !matches!(
                        expr,
                        Expr::PhaserExpr {
                            kind: PhaserKind::Begin,
                            ..
                        }
                    )
                {
                    self.lift_constant_initializer(expr, var_name);
                } else {
                    let was_var = matches!(expr, Expr::Var(_));
                    self.visit_expr_mut(expr);
                    // A lifted `my $r := BEGIN { $x }` now names `$x`'s
                    // container: the declaration binds it (ADR-19885).
                    if !was_var
                        && matches!(expr, Expr::Var(_))
                        && *bind == Some(crate::ast::bind_decl::BindKind::Scalar)
                    {
                        marks.bound = true;
                    }
                }
                for (name, argument) in custom_traits.iter_mut() {
                    let Some(argument) = argument else { continue };
                    if name == "default" {
                        self.lift_variable_default(var_name, type_constraint.as_deref(), argument);
                    }
                    self.visit_expr_mut(argument);
                }
                if let Some(e) = where_constraint {
                    self.visit_expr_mut(e);
                }
                if let Some((index, _)) = loc
                    && self.lift_var_traits(stmt, index)
                {
                    return;
                }
                self.bind_decl(stmt, loc.map(|(i, _)| i));
            }
            // The members of a grouped declaration are bound opaquely and not
            // walked: their initializers belong to the destructuring.
            crate::ast::sequence!(inner) => {
                for member in crate::ast::scope_members_mut(inner) {
                    match member {
                        Stmt::VarDecl {
                            name,
                            type_constraint,
                            custom_traits,
                            ..
                        } => {
                            for (trait_name, argument) in custom_traits.iter_mut() {
                                if let Some(argument) = argument
                                    && trait_name == "default"
                                {
                                    self.lift_variable_default(
                                        name,
                                        type_constraint.as_deref(),
                                        argument,
                                    );
                                    self.visit_expr_mut(argument);
                                }
                            }
                            self.bind_opaque(name.clone());
                        }
                        // `has ($.x, $.y) is default($t)`.
                        Stmt::HasDecl { .. } => self.walk_stmt(member, None),
                        // An exported type is its declaration plus a marker.
                        Stmt::ClassDecl { .. } | Stmt::Package { .. } if self.frames.is_empty() => {
                            self.walk_package(member)
                        }
                        Stmt::RoleDecl { .. } if self.frames.is_empty() => {
                            self.walk_detached(member, &mut Vec::new())
                        }
                        // A type declared in code with a header (`my class
                        // L:ver<4> { }`) is a type of its scope, as the bare
                        // declaration is below (#22141). Its header's literal
                        // adverbs are recorded when the parse composes it.
                        Stmt::RoleDecl { .. }
                        | Stmt::ClassDecl { .. }
                        | Stmt::Package { is_unit: false, .. } => {
                            self.walk_type_in_code(member);
                        }
                        // A nested `will begin` trait is a BEGIN-time effect
                        // this slice does not lift. A top-level one is split
                        // by the unit partition itself.
                        Stmt::Phaser {
                            kind: PhaserKind::Begin,
                            ..
                        } if !self.frames.is_empty() => self.lifted.halted = true,
                        _ => {}
                    }
                }
            }
            // A C-style loop's `init` declares into the loop's own scope.
            Stmt::Loop { .. } => {
                self.frames.push(Frame::default());
                walk_stmt_mut(self, stmt);
                self.frames.pop();
            }
            Stmt::For {
                iterable,
                param,
                param_def,
                params,
                params_def,
                body,
                ..
            } => {
                self.visit_expr_mut(iterable);
                let names = param.iter().chain(params.iter()).cloned();
                let defs: Vec<ParamDef> =
                    param_def.iter().chain(params_def.iter()).cloned().collect();
                self.walk_list(body, Self::params_frame(names, &defs), |w| {
                    if let Some(p) = param_def.as_mut() {
                        w.visit_param_mut(p);
                    }
                    w.visit_params(params_def);
                });
            }
            Stmt::SubDecl {
                name_expr,
                params,
                param_defs,
                signature_alternates,
                custom_traits,
                body,
                ..
            } => {
                let mut frame = Self::params_frame(params.iter().cloned(), param_defs);
                frame.owner = "Sub";
                let mut order = super::routine_order::RoutineOrder::default();
                let unit_sub = self.frames.is_empty();
                let nested = self.lifted.traited_types.len();
                self.walk_marked_list(body, frame, |w| {
                    if let Some(e) = name_expr {
                        w.visit_expr_mut(e);
                    }
                    w.visit_params(param_defs);
                    for (_, defs) in signature_alternates.iter_mut() {
                        w.visit_params(defs);
                    }
                    for e in custom_traits.iter_mut().filter_map(|(_, a)| a.as_mut()) {
                        w.visit_expr_mut(e);
                    }
                }, |stmt, at| {
                    if unit_sub {
                        order.note(stmt, at);
                    }
                });
                if nested == self.lifted.traited_types.len() {
                    order.apply(custom_traits, &mut self.lifted.effects);
                }
                // A package's own routines are reached through the package,
                // which a lifted phaser re-enters. Any other scope's are
                // copied into the lifted body.
                if !self.directly_in_real_package() {
                    self.declare_routine(stmt);
                }
            }
            // A method of a package body: only an INIT or CHECK in it is
            // lifted, to the unit's own sequence of them, which re-enters the
            // package (#10562).
            Stmt::MethodDecl {
                name_expr,
                params,
                param_defs,
                custom_traits,
                body,
                is_submethod,
                ..
            } if self.directly_in_package() => {
                let mut frame = Self::params_frame(params.iter().cloned(), param_defs);
                frame.owner = if *is_submethod { "Submethod" } else { "Method" };
                self.walk_list(body, frame, |w| {
                    if let Some(e) = name_expr {
                        w.visit_expr_mut(e);
                    }
                    w.visit_params(param_defs);
                    for e in custom_traits.iter_mut().filter_map(|(_, a)| a.as_mut()) {
                        w.visit_expr_mut(e);
                    }
                });
            }
            Stmt::Use {
                module,
                arg: Some(_),
                condition: None,
                ..
            } if module == "lib" && !self.frames.is_empty() && !self.in_package() => {
                self.lift_use_lib(stmt, loc)
            }
            // The routines of a class or package at the unit's level are
            // walked for their INIT and CHECK phasers; its BEGINs are not
            // lifted.
            Stmt::ClassDecl { .. } | Stmt::Package { .. }
                if self.frames.iter().all(|f| f.package.is_some()) =>
            {
                self.walk_package(stmt)
            }
            // A role, and a class or package declared in code, are walked
            // without a package to re-enter, and are recorded as a type of
            // their scope as before.
            Stmt::RoleDecl { .. }
            | Stmt::ClassDecl { .. }
            | Stmt::Package {
                is_unit: false,
                ..
            } => {
                self.walk_type_in_code(stmt);
            }
            // A BEGIN in a package or type body is not lifted: the declaration
            // is recorded and its body left alone.
            Stmt::SubsetDecl { predicate, .. } => {
                // `subset G of Int where BEGIN ...` (#23108).
                if let Some(predicate) = predicate {
                    self.walk_expr(predicate);
                }
                self.declare_type_or_import(stmt);
            }
            Stmt::EnumDecl { .. } => {
                if self.lift_enum_values(stmt) {
                    let plain = super::enum_values::without_values(stmt);
                    self.declare_type_or_import(&plain);
                } else {
                    self.declare_type_or_import(stmt);
                }
            }
            Stmt::Package { .. }
            | Stmt::Use { .. }
            | Stmt::No { .. }
            | Stmt::Need { .. }
            | Stmt::Import { .. } => self.declare_type_or_import(stmt),
            // The code blocks of a token, rule or regex are scopes of their own,
            // whose `BEGIN` statements are lifted (#12812).
            Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. } => {
                self.lift_declaration_begins(stmt);
                // A package's members are reached by name from a lifted
                // phaser, which re-enters the package; the others are copied
                // into the lifted body when they can be.
                if !self.directly_in_package() {
                    self.declare_token(stmt);
                }
            }
            // A has-scoped method outside a class belongs to no package and has
            // no name that code of the scope could mean.
            Stmt::MethodDecl {
                name_expr: None,
                is_my: false,
                is_our: false,
                is_export: false,
                custom_traits,
                ..
            } if custom_traits.is_empty() && !self.directly_in_package() => {}
            // A proto of a multi a lifted BEGIN calls is copied with its
            // candidates; so is a method outside a package, when it is lexical
            // (`my method`).
            Stmt::ProtoDecl { .. } | Stmt::MethodDecl { .. } if !self.directly_in_package() => {
                self.declare_routine(stmt)
            }
            Stmt::ProtoDecl { .. }
            | Stmt::MethodDecl { .. }
            | Stmt::ProtoToken { .. } => self.block_current_frame(),
            // An attribute's default runs in each `.new`, but a `BEGIN` in it
            // runs once, and so does the argument of `is default(...)`.
            Stmt::HasDecl {
                default,
                is_default,
                default_is_trait,
                ..
            } => {
                if let Some(value) = is_default {
                    self.lift_default_argument(value);
                    AttributeBegins(self).visit_expr_mut(value);
                }
                if *default_is_trait && is_default.is_some() {
                    default.clone_from(is_default);
                } else if let Some(value) = default {
                    AttributeBegins(self).visit_expr_mut(value);
                }
            }
            // Package bodies and the body copy of a nested method (whose
            // declaration is hoisted into its package) are package code too.
            Stmt::PackageRuntimeBody { .. }
            | Stmt::NestedMethodCapture { .. }
            | Stmt::DoesDecl { .. }
            | Stmt::TrustsDecl { .. } => {}
            _ => walk_stmt_mut(self, stmt),
        }
    }
}
